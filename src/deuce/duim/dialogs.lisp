;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM back-end for choosing from a menu

(defmethod deuce/choose-from-menu
    ((window <deuce-pane>) (items <sequence>)
     &key title value label-key value-key
          width height (multiple-sets? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (value (false-or <object>)) (success? <boolean>)))
  (multiple-value-bind (value (success? <boolean>)) (choose-from-menu items
                       :title title
                       :label-key label-key :value-key value-key
                       :value value
                       :owner (sheet-frame window)
                       :width width
                       :height height
                       :multiple-sets? multiple-sets?))
  (values (and success? value) success?))

(defmethod deuce/choose-from-dialog
    ((window <deuce-pane>) (items <sequence>)
     &key title value label-key value-key
          width height (selection-mode :|single|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (value (false-or <object>)) (success? <boolean>)
     (width (false-or <integer>)) (height (false-or <integer>))))
  (multiple-value-bind (value (success? <boolean>) width height) (choose-from-dialog items
                         :title title
                         :label-key label-key :value-key value-key
                         :value value
                         :owner (sheet-frame window)
                         :width width
                         :height height
                         :selection-mode selection-mode))
  (values (and success? value) success? width height))


;/ DUIM back-end for various dialogs

(defmethod information-dialog
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (sheet-frame window))))
  (notify-user (apply format-to-string format-string format-args)
              :owner frame :style :|information|))

(defmethod warning-dialog
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (sheet-frame window))))
  (notify-user (apply format-to-string format-string format-args)
              :owner frame :style :|warning|))

(defmethod yes-or-no-dialog
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-modifiers sealed))
 (declare (dylan-results (result <boolean>)))
  (let ((frame (sheet-frame window))))
  (multiple-value-bind (value exit-type) (notify-user (apply format-to-string format-string format-args)
                  :owner frame :style :|question| :exit-style :|yes-no|))
  (ignore value)
  (dylan-select exit-type
    :|yes| => t
    :|no| => nil))

(defmethod yes-no-or-cancel-dialog
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-modifiers sealed))
 (declare (dylan-results (result (type-union <boolean> (singleton :|cancel|)))))
  (let ((frame (sheet-frame window))))
  (multiple-value-bind (value exit-type) (notify-user (apply format-to-string format-string format-args)
                  :owner frame :style :|question| :exit-style :|yes-no-cancel|))
  (ignore value)
  (dylan-select exit-type
    :|yes| => t
    :|no| => nil
    :|cancel| => :|cancel|))


(defmethod open-file-dialog
    ((window <deuce-pane>) &key default default-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (pathname (false-or <pathname>))))
  (let ((frame (sheet-frame window))))
  (choose-file :owner frame
              :direction :|input|
              :if-does-not-exist :|ask|
              :default (and default (as <string> default))
              :default-type default-type))

(defmethod new-file-dialog
    ((window <deuce-pane>) &key default default-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (pathname (false-or <pathname>))))
  (let ((frame (sheet-frame window))))
  (choose-file :owner frame
              :direction :|output|
              :if-exists :|overwrite|                ; Deuce will take care of this
              :default (and default (as <string> default))
              :default-type default-type))


; These can be tweaked by the user...
(defparameter $buffer-box-width 500 (declare (dylan-type $buffer-box-width <integer>)))
(defparameter $buffer-box-height 300 (declare (dylan-type $buffer-box-height <integer>)))

(defmethod save-buffers-dialog
    ((window <deuce-pane>)
     &key (exit-label (false-or <string>)) (reason (false-or <string>))
          (buffers (false-or <sequence>)) (default-buffers (false-or <sequence>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffers (type-union <sequence> (singleton nil) (singleton :|cancel|)))
     (no-buffers? <boolean>)))
  ; Note that sheet-frame ~= window-frame for <deuce-gadget>
  (let ((frame (sheet-frame window))))
  (let ((editor (frame-editor (window-frame window)))))
  (do-save-buffers-dialog frame editor
                         :exit-label exit-label
                         :reason reason
                         :buffers buffers
                         :default-buffers default-buffers))

(defmethod do-save-buffers-dialog
    ((frame <frame>) (editor <editor>)
     &key (exit-label (false-or <string>)) (reason (false-or <string>))
          (buffers (false-or <sequence>)) (default-buffers (false-or <sequence>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffers (type-union <sequence> (singleton nil) (singleton :|cancel|)))
     (no-buffers? <boolean>)))
  (setf (funcall ; List all buffers but initially select only modified or non-file buffers.
  ; Only show the dialog if there are files needing to be saved.
  ;--- It would be nice to inform the user if either (1) an unmodified file
  ;--- was deleted from the file system and offer to re-save it, or (2) an
  ;--- unmodified file was changed on the file system
  ; Keep the set of buffers sorted...
  editor-buffers editor)
    (sort! (editor-buffers editor)
             :test (lambda (b1 b2)
                     (string-less? (buffer-name b1) (buffer-name b2)))))
  ; Use buffers passed in (if any), else all modified non-anonymous buffers
  (let ((all-buffers (or buffers
      (choose (lambda (b) (not (buffer-anonymous? b)))
               (editor-buffers editor))))))
  (let ((default-buffers (or default-buffers
      (choose (lambda (b) (and (buffer-modified? b) (not (special-purpose-buffer? b))))
               all-buffers)))))
  (cond ((empty? default-buffers)
    (values nil t))
  (t
    (let ((framem (frame-manager frame))))
    (let ((save-label "&Save")))
    (let ((all-label "Save &All")))
    (let ((cancel-label "Cancel")))
    (with-frame-manager framem
      (let ((result default-buffers)))
      (let ((reason-labels (and reason (string-to-labels reason)))))
      (let ((reason-layout (and (and reason-labels
                          (not (empty? reason-labels)))
                          (make <column-layout> :children reason-labels)))))
      (let ((buffers-box (make <list-box>
               :items all-buffers
               :value default-buffers
               :label-key list-buffers-buffer-name
               :selection-mode :|multiple|
               :activate-callback
                 (lambda (b)
                   (setf result (gadget-value b))
                   (exit-dialog b))))))
      (let ((reason-and-buffers (cond (reason-layout
            (make <column-layout>
                 :y-spacing 2
                 :children (vector reason-layout buffers-box)))
          (t
            buffers-box)))))
      (let ((save-button (make <push-button>
               :label save-label
               :activate-callback
                 (lambda (b)
                   (setf result (gadget-value buffers-box))
                   (exit-dialog b))))))
      (let ((all-button (make <push-button>
               :label all-label
               :activate-callback
                 (lambda (b)
                   (setf ; OK, so it doesn't really save them all,
                   ; it just saves all of the modified buffers
                   result default-buffers)
                   (exit-dialog b))))))
      (let ((exit-button (make <push-button>
               :label exit-label
               :activate-callback
                 (lambda (b)
                   (setf result nil)
                   (exit-dialog b))))))
      (let ((cancel-button (make <push-button>
               :label cancel-label
               :activate-callback
                 (lambda (b)
                   (setf result :|cancel|)
                   (exit-dialog b))))))
      (let ((layout (make <column-layout>
               :y-spacing 2
               :x-alignment :|right|
               :children
                 (vector reason-and-buffers
                        (make <row-layout>
                             :x-alignment :|right|
                             :x-spacing 2 :equalize-widths? t
                             :children
                               (cond (exit-label
                                 (vector save-button all-button exit-button cancel-button))
                               (t
                                 (vector save-button all-button cancel-button)))))))))
      (let ((dialog (make <dialog-frame>
                        :title "Save Files"
                        :layout layout
                        :input-focus buffers-box
                        :exit-buttons? nil        ; we'll do our own exit buttons
                        :exit-button exit-button
                        :cancel-button cancel-button
                        :mode :|modal|
                        :owner frame
                        ; Be consistent with 'choose-buffer-dialog'
                        :width (max $buffer-box-width 300)
                        :height (max $buffer-box-height 200)))))
      (setf (frame-default-button dialog) save-button)
      (let ((exit-status (start-dialog dialog))))
      (when exit-status
        (multiple-value-bind (width height) (frame-size dialog))
        (setf $buffer-box-width width)
        (setf $buffer-box-height height))
      (values (and exit-status result) nil)))))

; Return a sequence of <label>s, one per line in the string
(defun string-to-labels
    ((string <string>)) (declare (dylan-results (labels (false-or <stretchy-object-vector>))))
  (let ((string-stream (make <string-stream> :contents string))))
  (let ((lines (make <stretchy-vector>))) (declare (dylan-type lines <stretchy-object-vector>)))
  (loop for line = read-line (string-stream , :on-end-of-stream nil)
         then read-line (string-stream , :on-end-of-stream nil) ,
       :until ~ line do
    (add! lines (make <label> :label line)))
  lines)


(defmethod choose-buffer-dialog
    ((window <deuce-pane>)
     &key (title "Choose Document") (ok-label <string> "OK")
          (buffer (false-or <basic-buffer>) nil) (buffers nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffer (false-or <basic-buffer>))))
  (do-choose-buffers-dialog window
                           :title title
                           :ok-label ok-label :all-label nil
                           :buffers buffers :buffer buffer
                           :selection-mode :|single|))

(defmethod choose-buffers-dialog
    ((window <deuce-pane>)
     &key (title "Choose Documents")
          (ok-label <string> "OK") (all-label (false-or <string>) nil)
          (buffer (false-or <basic-buffer>) nil) (buffers nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffers (false-or <sequence>))))
  (do-choose-buffers-dialog window
                           :title title
                           :ok-label ok-label :all-label all-label
                           :buffers buffers :buffer buffer
                           :selection-mode :|multiple|))

(defun list-buffers-buffer-name
    ((b <buffer>)) (declare (dylan-results (name <string>)))
  (concatenate (cond ((buffer-modified? b) "*  ") (t "   "))
              (buffer-name b)))

(defmethod do-choose-buffers-dialog
    ((window <deuce-pane>)
     &key (title "Choose Document")
          (ok-label <string> "OK") (all-label (false-or <string>) nil)
          (buffer (false-or <basic-buffer>) nil) (buffers nil)
          (selection-mode :|single|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (result (false-or (type-union <buffer> <sequence>)))))
  (let ((frame (sheet-frame window))))                ; ~= window-frame for <deuce-gadget>
  (let ((framem (frame-manager frame))))
  (let ((buffer (or buffer (window-buffer window)))))
  (let ((editor (frame-editor (window-frame window)))))
  (setf (funcall ; Keep the set of buffers sorted...
  editor-buffers editor)
    (sort! (editor-buffers editor)
             :test (lambda (b1 b2)
                     (string-less? (buffer-name b1) (buffer-name b2)))))
  (let ((buffers (or buffers (choose (complement buffer-anonymous?) (editor-buffers editor))))))
  (let ((default (cond ((eq selection-mode :|single|) buffer) (t (vector buffer))))))
  (with-frame-manager framem
    (let ((result default)))
    (let ((buffers-box (make <list-box>
             :items buffers
             :value default
             :label-key list-buffers-buffer-name
             :selection-mode selection-mode
             :value-changed-callback
               (lambda (b)
                 (setf result (gadget-value b)))
             :activate-callback
               (lambda (b)
                 (setf result (gadget-value b))
                 (exit-dialog b))))))
    (let ((ok-button (make <push-button>
             :label ok-label
             :activate-callback
               (lambda (b)
                 (setf result (gadget-value buffers-box))
                 (exit-dialog b))))))
    (let ((all-button (make <push-button>
             :label all-label
             :activate-callback
               (lambda (b)
                 (setf result buffers)
                 (exit-dialog b))))))
    (let ((cancel-button (make <push-button>
             :label "Cancel"
             :activate-callback
               (lambda (b)
                 (setf result nil)
                 (exit-dialog b))))))
    (let ((layout (make <column-layout>
             :y-spacing 2
             :x-alignment :|right|
             :children
               (vector buffers-box
                      (make <row-layout>
                           :x-alignment :|right|
                           :x-spacing 2 :equalize-widths? t
                           :children
                             (cond (all-label
                               (vector ok-button all-button cancel-button))
                             (t
                               (vector ok-button cancel-button)))))))))
    (let ((dialog (make <dialog-frame>
                      :title title
                      :layout layout
                      :input-focus buffers-box
                      :exit-buttons? nil        ; we'll do our own exit buttons
                      :exit-button ok-button
                      :cancel-button cancel-button
                      :mode :|modal|
                      :owner frame
                      ; Be consistent with 'save-buffers-dialog'
                      :width (max $buffer-box-width 300)
                      :height (max $buffer-box-height 200)))))
    (setf (frame-default-button dialog) ok-button)
    (let ((exit-status (start-dialog dialog))))
    (when exit-status
      (multiple-value-bind (width height) (frame-size dialog))
      (setf $buffer-box-width width)
      (setf $buffer-box-height height))
    (and exit-status result)))


; This can be tweaked by the user...
(defparameter $choose-string-field-width 300 (declare (dylan-type $choose-string-field-width <integer>)))

(defmethod choose-string-dialog
    ((window <deuce-pane>)
     &key (default "") (prompt "String:") (title "Choose String")) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <string>))))
  (let ((framem (frame-manager window))))
  (with-frame-manager framem
    (let ((text-field (make <text-field>
             :min-width $choose-string-field-width
             :value default
             :activate-callback exit-dialog))))
    (let ((layout (make <table-layout>
             :x-spacing 8 :y-spacing 2
             :contents (vector (vector (make <label> :label prompt)
                                     text-field))))))
    (let ((dialog (make <dialog-frame>
                      :title title
                      :layout layout
                      :input-focus text-field
                      :mode :|modal|
                      :owner (sheet-frame window)))))
    (setf (text-selection text-field) t)
    (let ((exit-status (start-dialog dialog))))
    (when exit-status
      (multiple-value-bind (width height) (sheet-size text-field))
      (ignore height)
      (setf $choose-string-field-width width))
    (and exit-status (gadget-value text-field))))

(defmethod new-buffer-dialog
    ((window <deuce-pane>)
     &key (title "New Buffer")) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffer-name (false-or <string>))))
  (choose-string-dialog window :title title :prompt "Buffer name:"))

(defmethod edit-definition-dialog
    ((window <deuce-pane>) (name <string>)
     &key (title "Edit Definition")) (declare (dylan-modifiers sealed))
 (declare (dylan-results definition))
  (choose-string-dialog window :title title :prompt "Definition:" :default name))


(defmethod hack-matching-lines-dialog
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <string>)) operation))
  (let ((framem (frame-manager window))))
  (with-frame-manager framem
    (let ((text-field (make <text-field>
             :min-width $choose-string-field-width
             :value ""
             :activate-callback exit-dialog))))
    (let ((radio-box (make <radio-box>
             :value :|show-matching|
             :items (vector (vector :|show-matching| "Show &matching lines")
                      (vector :|show-non-matching| "Show &non-matching lines"))
             :value-key first
             :label-key second
             :orientation :|vertical|))))
    (let ((layout (make <table-layout>
             :x-spacing 8 :y-spacing 2
             :contents (vector (vector (make <label> :label "String:")
                                     text-field)
                              (vector (make <label> :label "Operation:")
                                     radio-box))))))
    (let ((dialog (make <dialog-frame>
                      :title "Do Matching Lines"
                      :layout layout
                      :input-focus text-field
                      :mode :|modal|
                      :owner (sheet-frame window)))))
    (setf (text-selection text-field) t)
    (let ((exit-status (start-dialog dialog))))
    (when exit-status
      (multiple-value-bind (width height) (sheet-size text-field))
      (ignore height)
      (setf $choose-string-field-width width))
    (cond (exit-status
      (values (gadget-value text-field) (gadget-value radio-box)))
    (t
      (values nil nil)))))


(defmethod goto-position-dialog
    ((window <deuce-pane>) (what <goto-target-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (number (false-or <integer>)) (what (false-or <goto-target-type>))))
  (let ((framem (frame-manager window))))
  (with-frame-manager framem
    (let ((number-label (make <label> :label "&Number:"))))
    (let ((number-field (make <text-field>
             :value-type <integer>
             :value-changing-callback
               (lambda (gadget)
                 (let ((dialog (sheet-frame gadget))))
                 (setf (dialog-exit-enabled? dialog)
                   (and (gadget-value gadget) (> (gadget-value gadget) 0))))))))
    (local (local-method focus-on-number-field (sheet)
            (setf (frame-input-focus (sheet-frame sheet)) number-field)))
    (let ((what-label (make <label> :label "Go to What:"))))
    (let ((what-box (make <radio-box>
             :value what
             :items (vector :|line| :|character|)
             :label-key (lambda (symbol)
                          (let ((string (as <string> symbol))))
                          (setf (aref string 0) (as-uppercase (aref string 0)))
                          (concatenate "&" string))
             :orientation :|horizontal|
             :value-changed-callback focus-on-number-field
             :activate-callback focus-on-number-field))))
    (let ((layout (make <table-layout>
             :x-spacing 8 :y-spacing 2
             :contents (vector (vector what-label what-box)
                              (vector number-label number-field))))))
    (let ((dialog (make <dialog-frame>
                      :title "Go To"
                      :layout layout
                      :input-focus number-field
                      :mode :|modal|
                      :owner (sheet-frame window)))))
    (let ((exit-status (start-dialog dialog))))
    (let ((number (gadget-value number-field))))
    (cond ((and exit-status number)
      (values number (gadget-value what-box)))
    (t
      (values nil nil)))))


;/ Search and Replace dialogs

; This can be tweaked by the user...
(defparameter $search-string-field-width 250 (declare (dylan-type $search-string-field-width <integer>)))

(defmethod string-search-dialog
    ((window <deuce-pane>)
     &key (string (false-or <byte-string>) nil)
          (reverse? <boolean> nil)
          (case-sensitive? <boolean> nil)
          (whole-word? <boolean> nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (window-frame window))))                ; ~= sheet-frame for <deuce-gadget>
  (let ((framem (frame-manager window))))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (with-frame-manager framem
    (let ((search-label (make <label> :label "Fi&nd what:"))))
    (let ((search-string (make <text-field>
             :min-width $search-string-field-width
             :value (or string "")
             :value-changing-callback
               (lambda (tf)
                 (setf (editor-search-string editor) (gadget-value tf)))
             :value-changed-callback
               (lambda (tf)
                 (window-note-search-string window (gadget-value tf)))
             :activate-callback
               (lambda (tf)
                 (ignore tf)
                 (with-editor-state-bound window
                   (find-next-or-previous-string frame)
                   (redisplay-window window)))))))
    (let ((reverse-button (make <check-button>
             :value reverse?
             :label "Search &backwards"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-reverse-search? editor) (gadget-value b)))))))
    (let ((whole-word-button (make <check-button>
             :value whole-word?
             :label "Match &whole word only"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-whole-word-search? editor) (gadget-value b)))))))
    (let ((case-button (make <check-button>
             :value case-sensitive?
             :label "Match &case"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-case-sensitive-search? editor) (gadget-value b)))))))
    (let ((next-button (make <push-button>
             :label "&Find Next"
             :activate-callback
               (lambda (b)
                 (ignore b)
                 (with-editor-state-bound window
                   (find-next-or-previous-string frame)
                   (redisplay-window window)))))))
    (let ((cancel-button (make <push-button>
             :label "Cancel"
             :activate-callback
               (lambda (b)
                 (window-note-search-string window nil)
                 (cancel-dialog b))))))
    (let ((replace-button (make <push-button>
             :label "&Replace..."
             :activate-callback
               (lambda (b)
                 ; Hide this dialog, start the next, then exit this.
                 (let ((dialog (sheet-frame b))))
                 (setf (frame-mapped? dialog) nil)
                 (string-replace-dialog
                   window
                    :string (editor-search-string editor)
                    :reverse? (editor-reverse-search? editor)
                    :whole-word? (editor-whole-word-search? editor)
                    :case-sensitive? (editor-case-sensitive-search? editor))
                 (exit-dialog dialog))))))
    (let ((layout (make <row-layout>
             :x-spacing 8
             :children (vector (make <table-layout>
                                   :x-spacing 8 :y-spacing 2
                                   :x-alignment (vector :|right| :|left|)
                                   :y-alignment :|center|
                                   :contents (vector (vector search-label search-string)
                                                    (vector nil reverse-button)
                                                    (vector nil whole-word-button)
                                                    (vector nil case-button)))
                              (make <column-layout>
                                   :y-spacing 2
                                   :equalize-widths? t
                                   :children (vector next-button
                                                    replace-button
                                                    cancel-button)))))))
    (let ((dialog (make <dialog-frame>
                      :title "Find"
                      :layout layout
                      :input-focus search-string
                      :exit-buttons? nil        ; we'll do our own exit buttons
                      :cancel-button cancel-button
                      :mode :|modeless|
                      :owner (sheet-frame window)))))
    (setf (text-selection search-string) t)
    (setf (frame-default-button dialog) next-button)
    (funcall ;--- The "nested" modeless dialog disappears on search failures in CAPI
    start-dialog dialog)
    (multiple-value-bind (width height) (sheet-size search-string))
    (ignore height)
    (setf $search-string-field-width width)
    ; If the search string is empty, set it back to #f
    (when (and (editor-search-string editor) (empty? (editor-search-string editor)))
      (setf (editor-search-string editor) nil)
      (window-note-search-string window nil))))

(defmethod string-replace-dialog
    ((window <deuce-pane>)
     &key (string (false-or <byte-string>) nil)
          (replace (false-or <byte-string>) nil)
          (reverse? <boolean> nil)
          (case-sensitive? <boolean> nil)
          (whole-word? <boolean> nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (local (local-method replace-or-find ((frame <editor-state-mixin>))
          (cond ((eq (frame-search-string-found? frame) (frame-buffer frame))
            (replace-next-or-previous-string frame)
            (find-next-or-previous-string frame))
          (t
            (funcall ; If the string hasn't been found yet, just find it, so that
            ; we don't unexpectedly replace the first occurrence
            find-next-or-previous-string frame)))))
  (let ((frame (window-frame window))))                ; ~= sheet-frame for <deuce-gadget>
  (let ((framem (frame-manager window))))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (with-frame-manager framem
    (let ((search-label (make <label> :label "Fi&nd what:"))))
    (let ((search-string (make <text-field>
             :min-width $search-string-field-width
             :value (or string "")
             :value-changing-callback
               (lambda (tf)
                 (setf (editor-search-string editor) (gadget-value tf)))
             :value-changed-callback
               (lambda (tf)
                 (window-note-search-string window (gadget-value tf)))
             :activate-callback
               (lambda (tf)
                 (ignore tf)
                 (with-editor-state-bound window
                   (find-next-or-previous-string frame)
                   (redisplay-window window)))))))
    (let ((replace-label (make <label> :label "Re&place with:"))))
    (let ((replace-string (make <text-field>
             :min-width $search-string-field-width
             :value (or replace "")
             :value-changing-callback
               (lambda (tf)
                 (setf (editor-replace-string editor) (gadget-value tf)))
             :activate-callback
               (lambda (tf)
                 (ignore tf)
                 (with-editor-state-bound window
                   (replace-or-find frame)
                   (redisplay-window window)))))))
    (let ((reverse-button (make <check-button>
             :value reverse?
             :label "Search &backwards"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-reverse-search? editor) (gadget-value b)))))))
    (let ((whole-word-button (make <check-button>
             :value whole-word?
             :label "Match &whole word only"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-whole-word-search? editor) (gadget-value b)))))))
    (let ((case-button (make <check-button>
             :value case-sensitive?
             :label "Match &case"
             :value-changed-callback
               (lambda (b)
                 (setf (editor-case-sensitive-search? editor) (gadget-value b)))))))
    (let ((next-button (make <push-button>
             :label "&Find Next"
             :activate-callback
               (lambda (b)
                 (ignore b)
                 (with-editor-state-bound window
                   (find-next-or-previous-string frame)
                   (redisplay-window window)))))))
    (let ((cancel-button (make <push-button>
             :label "Cancel"
             :activate-callback
               (lambda (b)
                 (window-note-search-string window nil)
                 (cancel-dialog b))))))
    (let ((replace-button (make <push-button>
             :label "&Replace"
             :activate-callback
               (lambda (b)
                 (ignore b)
                 (with-editor-state-bound window
                   (replace-or-find frame)
                   (redisplay-window window)))))))
    (let ((replace-all-button (make <push-button>
             :label "Replace &All"
             :activate-callback
               (lambda (b)
                 (ignore b)
                 (with-editor-state-bound window
                   (replace-next-or-previous-string frame :replace-all? t)
                   (redisplay-window window)))))))
    (let ((layout (make <row-layout>
             :x-spacing 8
             :children (vector (make <table-layout>
                                   :x-spacing 8 :y-spacing 2
                                   :x-alignment (vector :|right| :|left|)
                                   :y-alignment :|center|
                                   :contents (vector (vector search-label search-string)
                                                    (vector replace-label replace-string)
                                                    (vector nil reverse-button)
                                                    (vector nil whole-word-button)
                                                    (vector nil case-button)))
                              (make <column-layout>
                                   :y-spacing 2
                                   :equalize-widths? t
                                   :children (vector next-button
                                                    replace-button
                                                    replace-all-button
                                                    cancel-button)))))))
    (let ((dialog (make <dialog-frame>
                      :title "Replace"
                      :layout layout
                      :input-focus search-string
                      :exit-buttons? nil        ; we'll do our own exit buttons
                      :cancel-button cancel-button
                      :mode :|modeless|
                      :owner (sheet-frame window)))))
    (setf (text-selection search-string) t)
    (setf (frame-default-button dialog) next-button)
    (funcall ;--- The "nested" modeless dialog disappears on search failures in CAPI
    start-dialog dialog)
    (multiple-value-bind (width height) (sheet-size search-string))
    (ignore height)
    (setf $search-string-field-width width)
    ; If the search string is empty, set it back to #f
    (when (and (editor-search-string editor) (empty? (editor-search-string editor)))
      (setf (editor-search-string editor) nil)
      (window-note-search-string window nil))
    (when (and (editor-replace-string editor) (empty? (editor-replace-string editor)))
      (setf (editor-replace-string editor) nil))))


;/ Configuration dialog

(define-pane <input-policy-page>
  sealed slot %command-set-policy :: (equal <command-set-policy> :|emacs|) ,
    :init-keyword :command-set-policy
  sealed slot %alt-key-is-meta? :: (equal <boolean> t) ,
    :init-keyword :alt-key-is-meta?
  sealed slot %initial-click-moves-point? :: (equal <boolean> nil) ,
    :init-keyword :initial-click-moves-point?
  pane (%command-set-pane pane)
    (make <option-box>
         :value (%command-set-policy pane)
         :value-changed-callback
           (lambda (box) (setf (%command-set-policy pane) (gadget-value box)))
         :items (vector :|emacs| :|windows|)
         :label-key
           (lambda (symbol) (string-capitalize (as <string> symbol))))
  pane (%alt-key-pane pane)
    (make <check-button>
         :value (%alt-key-is-meta? pane)
         :label "Use &Alt key like Emacs 'meta' key"
         :value-changed-callback
           (lambda (button) (setf (%alt-key-is-meta? pane) (gadget-value button))))
  pane (%initial-click-pane pane)
    (make <check-button>
         :value (%initial-click-moves-point? pane)
         :label "Reposition the cursor on the &first mouse click in a window"
         :value-changed-callback
           (lambda (button) (setf (%initial-click-moves-point? pane) (gadget-value button))))
  (layout pane)
    (vertically :spacing 2
      (labelling "&Keyboard layout:")
        (%command-set-pane pane))
      (%alt-key-pane pane)
      (%initial-click-pane pane))
end pane <input-policy-page>

(define-pane <editing-policy-page>
  sealed slot %clipboard-policy :: (equal <boolean> t) ,
    :init-keyword :clipboard-policy
  sealed slot %typing-replaces-selection? :: (equal <boolean> nil) ,
    :init-keyword :typing-replaces-selection?
  sealed slot %unselected-copy-policy :: (equal <unselected-copy-policy> :|copy-line|) ,
    :init-keyword :unselected-copy-policy
  sealed slot %next-line-adds-newline? :: (equal <boolean> t) ,
    :init-keyword :next-line-adds-newline?
  sealed slot %undo-past-save-policy :: (equal <boolean> nil) ,
    :init-keyword :undo-past-save-policy
  sealed slot %confirm-kill-buffer? :: (equal <boolean> nil) ,
    :init-keyword :confirm-kill-buffer?
  sealed slot %new-file-buffer? :: (equal <boolean> t) ,
    :init-keyword :new-file-buffer?
  pane (%clipboard-pane pane)
    (make <check-button>
         :value (%clipboard-policy pane)
         :label "Use the &clipboard as well as the 'kill ring' for 'Cut' and 'Copy'"
         :value-changed-callback
           (lambda (button) (setf (%clipboard-policy pane) (gadget-value button))))
  pane (%typing-pane pane)
    (make <check-button>
         :value (%typing-replaces-selection? pane)
         :label "&Replace the selection when a character is typed"
         :value-changed-callback
           (lambda (button) (setf (%typing-replaces-selection? pane) (gadget-value button))))
  pane (%unselected-pane pane)
    (make <check-button>
         :value (eq (%unselected-copy-policy pane) :|copy-line|)
         :label "Copy the current &line with 'Copy' if there is no selection"
         :value-changed-callback
           (lambda (button)
             (setf (%unselected-copy-policy pane)
               (cond ((gadget-value button) :|copy-line|) (t :|nothing|)))))
  pane (%next-line-pane pane)
    (make <check-button>
         :value (%next-line-adds-newline? pane)
         :label "Add a blank line when the cursor &moves down at the end of a file"
         :value-changed-callback
           (lambda (button) (setf (%next-line-adds-newline? pane) (gadget-value button))))
  pane (%undo-pane pane)
    (make <check-button>
         :value (%undo-past-save-policy pane)
         :label "Maintain files' &undo/redo history after saving them"
         :value-changed-callback
           (lambda (button) (setf (%undo-past-save-policy pane) (gadget-value button))))
  pane (%confirm-pane pane)
    (make <check-button>
         :value (%confirm-kill-buffer? pane)
         :label "Offer a choice of file when cl&osing a file from the keyboard"
         :value-changed-callback
           (lambda (button) (setf (%confirm-kill-buffer? pane) (gadget-value button))))
  pane (%new-file-pane pane)
    (make <check-button>
         :value (%new-file-buffer? pane)
         :label "Ask for a file name when creating a &new file"
         :value-changed-callback
           (lambda (button) (setf (%new-file-buffer? pane) (gadget-value button))))
  (layout pane)
    (vertically :spacing 2
      (%clipboard-pane pane)
      (%typing-pane pane)
      (%unselected-pane pane)
      (%next-line-pane pane)
      (%undo-pane pane)
      (%confirm-pane pane)
      (%new-file-pane pane)))

(defun describe-font
    ((font <font>))
 (declare (dylan-results (description <string>)))
  (let ((integer-size (font-point-size font))))
  (let ((weight (font-weight font))))
  (let ((slant (font-slant font))))
  (concatenate (or (font-name font) "(Unspecified font)")
              (cond ((and (instance? weight <symbol>) (not (eq weight :|normal|)))
                (concatenate " " (as <string> weight)))
              (t ""))
              (cond ((and (instance? slant <symbol>)
                  (not (or (eq slant :|normal|) (eq slant :|roman|))))
                (concatenate " " (as <string> slant)))
              (t ""))
              ", "
              (cond (integer-size
                (integer-to-string integer-size))
              (t
                "(Unspecified size)"))))

(define-pane <display-policy-page>
  sealed slot %marking-policy :: (equal <marking-policy> :|end-of-line|) ,
    :init-keyword :marking-policy
  sealed slot %scrolling-moves-point? :: (equal <boolean> t) ,
    :init-keyword :scrolling-moves-point?
  sealed slot %fixed-frame-buffer? :: (equal <boolean> nil) ,
    :init-keyword :fixed-frame-buffer?
  sealed slot (equal %font $default-font) ,
    :init-keyword :default-font
  sealed slot %tab-stop-size :: (equal (limited <integer> :min 1 :max 10) 8) ,
    :init-keyword :tab-stop-size
  sealed slot %show-separators? :: (equal <boolean> t) ,
    :init-keyword :show-separators?
  sealed slot %show-path-in-title? :: (equal <boolean> t) ,
    :init-keyword :show-path-in-title?
  pane (%marking-pane pane)
    (make <option-box>
         :value (%marking-policy pane)
         :value-changed-callback
           (lambda (box) (setf (%marking-policy pane) (gadget-value box)))
         :items (vector (vector :|end-of-line| "the last character in each line.")
                  (vector :|right-margin| "the right edge of the visible area."))
         :value-key first :label-key second)
  pane (%font-description-pane pane)
    (make <text-field>
         :value (describe-font (%font pane))
         :read-only? t)
  pane (%choose-font-pane pane)
    (make <push-button> :label "Choose &Font..."
         :activate-callback
           (lambda (button)
             (let ((new-text-style (choose-text-style
                   :owner (sheet-frame pane)
                    :default
                      (standardize-text-style
                        (port pane) (make-duim-text-style nil (%font pane)))
                    :fixed-width-only? t))))
             (when new-text-style
               (setf (%font pane) (make-font-from-duim-text-style new-text-style))
               (setf (gadget-value (%font-description-pane pane))
                 (describe-font (%font pane))))))
  ;--- We don't support this yet, so don't advertise it
  #| pane %tab-pane (pane)
       make(<spin-box>,
            value: pane.%tab-stop-size,
            value-changed-callback:
              method (box) pane.%tab-stop-size := gadget-value(box) end,
            items: range(from: 1, to: 10)); |#
  pane (%scrolling-pane pane)
    (make <check-button>
         :value (%scrolling-moves-point? pane)
         :label "Keep the cursor within the visible area when &scrolling with the scroll bar"
         :value-changed-callback
           (lambda (button) (setf (%scrolling-moves-point? pane) (gadget-value button))))
  pane (%fixed-frame-pane pane)
    (make <check-button>
         :value (%fixed-frame-buffer? pane)
         :label "Associate each opened file with a separate &window"
         :value-changed-callback
           (lambda (button) (setf (%fixed-frame-buffer? pane) (gadget-value button))))
  pane (%show-separators-pane pane)
    (make <check-button>
         :value (%show-separators? pane)
         :label "Show separator &lines between Dylan definitions"
         :value-changed-callback
           (lambda (button) (setf (%show-separators? pane) (gadget-value button))))
  pane (%show-path-pane pane)
    (make <check-button>
         :value (%show-path-in-title? pane)
         :label "Show the &path with the file name in editor window titles"
         :value-changed-callback
           (lambda (button) (setf (%show-path-in-title? pane) (gadget-value button))))
  (layout pane)
    (vertically :spacing 2
      (make <table-layout>
           :x-spacing 2 :y-spacing 2
           :y-alignment :|center|
           :contents (vector (vector (make <label> :label "&Highlight selection to:")
                                   (%marking-pane pane))
                            (vector (make <label> :label "Default font:")
                                   (horizontally :x-spacing 4
                                     (%font-description-pane pane)
                                     (%choose-font-pane pane))) #|,
                            vector(make(<label>, label: "&Default tab width:"),
                                   pane.%tab-pane) |#))
      (%scrolling-pane pane)
      (%fixed-frame-pane pane)
      (%show-separators-pane pane)
      (%show-path-pane pane)))

(define-pane <search-policy-page>
  sealed slot %wrap-searches? :: (equal <boolean> t) ,
    :init-keyword :wrap-searches?
  sealed slot %use-isearch? :: (equal <boolean> t) ,
    :init-keyword :use-isearch?
  pane (%wrap-pane pane)
    (make <check-button>
         :value (%wrap-searches? pane)
         :label "Restart &searching from the top/bottom of the file when a search fails"
         :value-changed-callback
           (lambda (button) (setf (%wrap-searches? pane) (gadget-value button))))
  pane (%isearch-pane pane)
    (make <check-button>
         :value (%use-isearch? pane)
         :label "Use Emacs-style &incremental search as the default search"
         :value-changed-callback
           (lambda (button) (setf (%use-isearch? pane) (gadget-value button))))
  (layout pane)
    (vertically :spacing 2
      (%wrap-pane pane)
      (%isearch-pane pane)))

;--- It would be so nice to put this _outside_ of the property pages...
(define-pane <restore-defaults-pane>
  sealed slot %input-page :: <input-policy-page> ,
    :required-init-keyword :input-page
  sealed slot %editing-page :: <editing-policy-page> ,
    :required-init-keyword :editing-page
  sealed slot %display-page :: <display-policy-page> ,
    :required-init-keyword :display-page
  sealed slot %search-page :: <search-policy-page> ,
    :required-init-keyword :search-page
  pane (%windows-defaults-pane pane)
    (make <push-button> :label "Restore &Windows defaults"
         :activate-callback
           (lambda (button)
             (ignore button)
             (update-pages-from-policy $windows-editor-policy pane)))
  pane (%emacs-defaults-pane pane)
    (make <push-button> :label "Restore &Emacs defaults"
         :activate-callback
           (lambda (button)
             (ignore button)
             (update-pages-from-policy $emacs-editor-policy pane)))
  (layout pane)
    (vertically :y-spacing 2 :equalize-widths? t
      (make <label> :label "Select an editor style to reset all options:")
      (%windows-defaults-pane pane)
      (%emacs-defaults-pane pane)))

(defmethod update-pages-from-policy
    ((policy <editor-policy>) (pane <restore-defaults-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (input editing display search) (values (%input-page pane) (%editing-page pane)
             (%display-page pane) (%search-page pane)))
  (setf (gadget-value (%command-set-pane input) :do-callback? t)
    (command-set-policy policy))
  (setf (gadget-value (%alt-key-pane input) :do-callback? t)
    (alt-key-is-meta? policy))
  (setf (gadget-value (%initial-click-pane input) :do-callback? t)
    (initial-click-moves-point? policy))
  (setf (gadget-value (%clipboard-pane editing) :do-callback? t)
    (clipboard-policy policy))
  (setf (gadget-value (%typing-pane editing) :do-callback? t)
    (typing-replaces-selection? policy))
  (setf (gadget-value (%unselected-pane editing) :do-callback? t)
    (eq (unselected-copy-policy policy) :|copy-line|))
  (setf (gadget-value (%next-line-pane editing) :do-callback? t)
    (next-line-adds-newline? policy))
  (setf (gadget-value (%undo-pane editing) :do-callback? t)
    (undo-past-save-policy policy))
  (setf (gadget-value (%confirm-pane editing) :do-callback? t)
    (confirm-kill-buffer? policy))
  (setf (gadget-value (%new-file-pane editing) :do-callback? t)
    (new-file-buffer? policy))
  (setf (gadget-value (%marking-pane display) :do-callback? t)
    (marking-policy policy))
  (setf (gadget-value (%scrolling-pane display) :do-callback? t)
    (scrolling-moves-point? policy))
  (setf (gadget-value (%font-description-pane display) :do-callback? t)
    (describe-font (default-font policy)))
  (setf (funcall #| gadget-value(display.%tab-pane, do-callback?: #t)
       := tab-stop-size(policy); |#
  gadget-value (%fixed-frame-pane display) :do-callback? t)
    (fixed-frame-buffer? policy))
  (setf (gadget-value (%show-separators-pane display) :do-callback? t)
    (show-section-separators? policy))
  (setf (gadget-value (%show-path-pane display) :do-callback? t)
    (show-path-in-title? policy))
  (setf (gadget-value (%wrap-pane search) :do-callback? t)
    (wrap-searches? policy))
  (setf (gadget-value (%isearch-pane search) :do-callback? t)
    (use-isearch? policy)))

(defconstant $configuration-dialog-mode :|modal|)

(defmethod configuration-dialog
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (policy (false-or <editor-policy>))))
  ; Note that sheet-frame ~= window-frame for <deuce-gadget>
  (let ((frame (sheet-frame window))))
  (let ((editor (frame-editor (window-frame window)))))
  (let ((framem (frame-manager window))))
  (let ((policy (editor-policy editor))))
  (with-frame-manager framem
    (let ((input-policy-page (make <input-policy-page>
             :command-set-policy (command-set-policy policy)
             :alt-key-is-meta? (alt-key-is-meta? policy)
             :initial-click-moves-point? (initial-click-moves-point? policy)))))
    (let ((editing-policy-page (make <editing-policy-page>
             :clipboard-policy (clipboard-policy policy)
             :typing-replaces-selection? (typing-replaces-selection? policy)
             :unselected-copy-policy (unselected-copy-policy policy)
             :next-line-adds-newline? (next-line-adds-newline? policy)
             :undo-past-save-policy (undo-past-save-policy policy)
             :confirm-kill-buffer? (confirm-kill-buffer? policy)
             :new-file-buffer? (new-file-buffer? policy)))))
    (let ((display-policy-page (make <display-policy-page>
             :marking-policy (marking-policy policy)
             :scrolling-moves-point? (scrolling-moves-point? policy)
             :default-font (default-font policy)
             :tab-stop-size (tab-stop-size policy)
             :fixed-frame-buffer? (fixed-frame-buffer? policy)
             :show-separators? (show-section-separators? policy)
             :show-path-in-title? (show-path-in-title? policy)))))
    (let ((search-policy-page (make <search-policy-page>
             :wrap-searches? (wrap-searches? policy)
             :use-isearch? (use-isearch? policy)))))
    (let ((restore-defaults-pane (make <restore-defaults-pane>
             :input-page input-policy-page
             :editing-page editing-policy-page
             :display-page display-policy-page
             :search-page search-policy-page))))
    (let ((pages (vector (make <property-page>
                            :child input-policy-page :label "&Input")
                       (make <property-page>
                            :child editing-policy-page :label "&Editing")
                       (make <property-page>
                            :child display-policy-page :label "&Display")
                       (make <property-page>
                            :child search-policy-page :label "&Search")
                       (make <property-page>
                            :child restore-defaults-pane :label "&Restore")))))
    (local (local-method make-policy (dialog)
            (ignore dialog)
            (make <editor-policy>
                 :command-set-policy (%command-set-policy input-policy-page)
                 :alt-key-is-meta? (%alt-key-is-meta? input-policy-page)
                 :initial-click-moves-point? (%initial-click-moves-point? input-policy-page)
                 :clipboard-policy (%clipboard-policy editing-policy-page)
                 :typing-replaces-selection? (%typing-replaces-selection? editing-policy-page)
                 :unselected-copy-policy (%unselected-copy-policy editing-policy-page)
                 :next-line-adds-newline? (%next-line-adds-newline? editing-policy-page)
                 :undo-past-save-policy (%undo-past-save-policy editing-policy-page)
                 :confirm-kill-buffer? (%confirm-kill-buffer? editing-policy-page)
                 :new-file-buffer? (%new-file-buffer? editing-policy-page)
                 :marking-policy (%marking-policy display-policy-page)
                 :scrolling-moves-point? (%scrolling-moves-point? display-policy-page)
                 :default-font (%font display-policy-page)
                 :tab-stop-size (%tab-stop-size display-policy-page)
                 :fixed-frame-buffer? (%fixed-frame-buffer? display-policy-page)
                 :show-section-separators? (%show-separators? display-policy-page)
                 :show-path-in-title? (%show-path-in-title? display-policy-page)
                 :wrap-searches? (%wrap-searches? search-policy-page)
                 :use-isearch? (%use-isearch? search-policy-page))))
    ;---*** How do we get a "Revert" button, now that we can support reversion?
    ;--- We can't, as a <property-frame> maps onto a Win32 custom control,
    ;--- which doesn't allow you to add things except inside the pages :-(
    (let ((dialog (make <property-frame>
                      :title "Editor Options"
                      :pages pages
                      :min-width 450 :min-height 250
                      :apply-callback
                        (and (eq $configuration-dialog-mode :|modeless|)
                        (lambda (dialog)
                            (setf (editor-policy editor) (make-policy dialog))))
                      :mode $configuration-dialog-mode
                      :owner (sheet-frame window)))))
    (let ((exit-status (start-dialog dialog))))
    (and exit-status (make-policy dialog))))
