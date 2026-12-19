;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Dylan mode

;--- We should really have <dylan-syntax-mixin> that gets used by
;--- both <dylan-mode> and <dylan-shell-mode>
(defclass <dylan-mode> (<language-mode>) () (declare (dylan-modifiers open)))

(defmethod initialize-major-mode
    ((mode <dylan-mode>) &key (command-set (mode-command-set mode))) (declare (dylan-results))
  (next-method)
  (let ((command-set (install-dylan-mode-bindings mode command-set))))
  ; Install a few more things for Dylan mode only
  (let ((nothing 0)))
  (let ((shift $shift-key)))
  (let ((control $control-key)))
  (let ((meta $meta-key)))
  (let ((control+shift (logior $control-key $shift-key))))
  (dylan-select command-set-name (command-set)
    :|emacs| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector #\C control evaluate-region)
                    (vector #\C meta evaluate-buffer)
                    (vector #\M control macroexpand-region)
                    (vector :|f7| nothing build-project)
                    (vector :|f7| control clean-build-project)
                    (vector :|f7| control+shift evaluate-region))
      (let ((command-table (control-x-command-table command-set))))
      (add-commands! command-table
                    (vector #\c control build-project)
                    (vector #\c nothing clean-build-project))
      (let ((command-table (escape-command-table command-set))))
      (add-commands! command-table
                    (vector #\C nothing evaluate-buffer))
    :|windows| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector :|f7| nothing build-project)
                    (vector :|f7| control clean-build-project)
                    (vector :|f7| control+shift evaluate-region))
    otherwise =>
      (vector)))

(defmethod install-dylan-mode-bindings
    ((mode <major-mode>) (command-set <standard-command-set>))
 (declare (dylan-results (command-set <standard-command-set>)))
  (let ((nothing 0)))
  (let ((shift $shift-key)))
  (let ((control $control-key)))
  (let ((meta $meta-key)))
  (let ((control+meta (logior $control-key $meta-key))))
  (let ((control+shift (logior $control-key $shift-key))))
  (let ((meta+shift (logior $meta-key $shift-key))))
  (let ((command-set (copy-command-set command-set))))
  (setf (mode-command-set mode) command-set)
  (dylan-select command-set-name (command-set)
    :|emacs| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector #\f control+meta forward-expression)
                    (vector #\b control+meta backward-expression)
                    (vector #\u control+meta up-expression)
                    (vector #\d control+meta down-expression)
                    (vector #\a control+meta start-of-definition)
                    (vector #\e control+meta end-of-definition)
                    (vector :|right| meta forward-expression)
                    (vector :|left| meta backward-expression)
                    (vector :|up| meta up-expression)
                    (vector :|down| meta down-expression)
                    (vector :|prior| meta start-of-definition)
                    (vector :|next| meta end-of-definition)
                    (vector :|delete| control+meta delete-expression)
                    (vector :|backspace| control+meta rubout-expression)
                    (vector #\k control+meta delete-expression)
                    (vector #\t control+meta transpose-expressions)
                    (vector #\; control insert-comment)
                    (vector :|tab| control insert-tab)
                    (vector :|tab| nothing indent-line)
                    (vector #\\ control+meta indent-region)
                    (vector #\q control+meta indent-expression)
                    (vector #\) meta dylan-insert-block-end)
                    (vector #\. meta edit-definition)
                    (vector #\i control+meta complete-name)
                    (vector #\A control show-arglist)
                    (vector #\D control show-documentation)
                    (vector #\V control describe-object)
                    (vector #\O control+meta browse-object)
                    (vector #\C control+meta browse-class)
                    (funcall ;---*** Clashes with Debugger's stepping bindings
                    ;---*** vector(#"f12", nothing,   complete-name),
                    vector :|f2| nothing browse-object)
                    (vector :|f2| control browse-class)
                    (vector :|f2| shift edit-definition))
      (let ((command-table (control-x-command-table command-set))))
      (add-commands! command-table
                    (vector #\; control comment-region))
      (let ((command-table (escape-command-table command-set))))
      (add-commands! command-table
                    (vector #\f control forward-expression)
                    (vector #\b control backward-expression)
                    (vector #\u control up-expression)
                    (vector #\d control down-expression)
                    (vector #\a control start-of-definition)
                    (vector #\e control end-of-definition)
                    (vector :|delete| control delete-expression)
                    (vector :|backspace| control rubout-expression)
                    (vector #\k control delete-expression)
                    (vector #\t control transpose-expressions)
                    (vector #\\ control indent-region)
                    (vector #\q control indent-expression)
                    (vector #\) nothing dylan-insert-block-end)
                    (vector #\. nothing edit-definition)
                    (vector #\i control complete-name)
                    (vector #\O control browse-object)
                    (vector #\C control browse-class))
    :|windows| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector :|right| meta forward-expression)
                    (vector :|left| meta backward-expression)
                    (vector :|up| meta up-expression)
                    (vector :|down| meta down-expression)
                    (vector :|prior| meta start-of-definition)
                    (vector :|next| meta end-of-definition)
                    (vector :|tab| nothing indent-region)
                    (vector #\i control insert-tab)
                    (funcall ;---*** Clashes with Debugger's stepping bindings
                    ;---*** vector(#"f12", nothing,   complete-name),
                    vector :|f1| meta show-documentation)
                    (vector :|f2| nothing browse-object)
                    (vector :|f2| control browse-class)
                    (vector :|f2| shift edit-definition))
    otherwise =>
      (vector))
  command-set)

(progn
  (setf (gethash *keyword->major-mode* :|dylan|) <dylan-mode>)
  (setf (gethash *file-type->major-mode* :|dylan|) <dylan-mode>))

(defmethod mode-name
    ((mode <dylan-mode>)) (declare (dylan-results (name <byte-string>)))
  "Dylan")

(defmethod source-file-type
    ((mode <dylan-mode>)) (declare (dylan-results file-type))
  :|dylan|)


;/ Dylan sections

(defclass <dylan-section> (<definition-section>) ((dylan-slot
  ; The line in which the define word is contained
  sealed slot section-defining-line :: false-or (<basic-line>) = nil ,
    :init-keyword :defining-line) (dylan-slot
  sealed slot %signature :: false-or (<dylan-signature>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-section>))
(define-domain initialize sealed <dylan-section>)

(defmethod section-definition-signature
    ((section <dylan-section>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (signature (false-or <dylan-signature>))))
  (or (%signature section) (compute-section-signature section)))

(defmethod section-definition-name
    ((section <dylan-section>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (name (false-or <string>))))
  (let ((signature (section-definition-signature section))))
  (and signature (signature-name signature)))

(defmethod section-definition-type
    ((section <dylan-section>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (type (false-or <symbol>))))
  (let ((signature (section-definition-signature section))))
  (and signature (signature-type signature)))

(defmethod do-note-line-changed
    ((mode <dylan-mode>) (line <basic-line>)) (declare (dylan-results (line <basic-line>)))
  (let ((section (line-section line))))
  (when (and section (eq line (section-defining-line section)))
    (setf (%signature section) nil)
    (funcall ; Make each window redisplay the Dylan definition line for this section
    do-associated-windows window :: (equal <basic-window> *editor-frame*))
      (let ((buffer (window-buffer window))))
      (when (and buffer (buffer-contains-section? buffer section))
        (let ((definition-line (section-start-line section))))
        (when (structural-diagram-line? definition-line)
          (setf (line-modification-tick definition-line) (tick))
          (queue-redisplay window $display-line
                          :line definition-line :index 0)))))
  (next-method)
end (local-method do-note-line-changed (dylan:semicolon)


;/ Dylan definition nodes

(defclass <dylan-definition-node> (<definition-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-definition-node>))
(define-domain initialize sealed <dylan-definition-node>)

(defclass <dylan-header-node> (<header-node>) ((dylan-slot
  sealed slot node-module-name :: false-or (<byte-string>) = nil ,
    :init-keyword :module-name)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-header-node>))
(define-domain initialize sealed <dylan-header-node>)


;/ Dylan "divider lines"

; A divider line that appears at the beginning of each Dylan section,
; except for the header section
(defclass <dylan-definition-line> (<structural-diagram-line>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-definition-line>))
(define-domain initialize sealed <dylan-definition-line>)

(defparameter $dylan-definition-line-color (make-color 150 150 150))

(defmethod line-visible-in-window?
    ((line <dylan-definition-line>) (window <basic-window>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (visible? <boolean>)))
  (not (window-hide-section-separators? window)))

; Note that this method is intentionally not on <dylan-mode> because
; it's possible to get <dylan-definition-line>s into non-Dylan buffers
(defmethod display-line
    ((line <dylan-definition-line>) (mode <major-mode>) (window <basic-window>)
     (x <integer>) (y <integer>)
     &key :start (_start <integer> 0) :end _end (align-y :|top|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore _end)
  (unless (window-hide-section-separators? window)
    (when (equal _start 0)                ; no icon on continuation lines
      (let ((name (section-definition-name (line-section line)))))
      (let ((font (window-default-font window))))
      (let ((color $dylan-definition-line-color)))
      ; Make the definition line only as wide as the visible part of the screen
      (multiple-value-bind (width height) (window-viewport-size window))
      (ignore height)
      (let ((xoff1 5)))
      (let ((xoff2 6)))
      (multiple-value-bind (fw fh fa fd) (font-metrics window font))
      (ignore fw fd)
      (let ((height fh)))
      (let ((baseline fa)))
      (when (eq align-y :|baseline|)
        (funcall ; Normalize the Y coordinate as though we are using 'align-y: #"top"'
        dec! y baseline))
      (let ((line-y (+ y (floor/ height 2)))))
      (cond (name
        ; Here is the layout of the graphic we are drawing:
        ;        xoff1 line-width xoff2 name-width xoff2 line-width xoff1
        ;  |<-->|<--->|<-------->|<--->|<-------->|<--->|<-------->|<--->|
        ;  0    x                                                        width
        (let ((name-width (string-size window name :font font))))
        (let ((line-width (max 0 (- (- (floor/ (- (- width x) name-width) 2) xoff1) xoff2)))))
        (draw-line window
                  (+ x xoff1) line-y
                  (+ (+ x xoff1) line-width) line-y
                  :thickness 1 :color color)
        (draw-line window
                  (- width xoff1) line-y
                  (- (- width xoff1) line-width) line-y
                  :thickness 1 :color color)
        (draw-string window name
                    (+ (+ (+ x xoff1) line-width) xoff2) y
                    :font font :color color :align-y :|top|))
      (t
        (draw-line window
                  (+ x xoff1) line-y
                  (- (+ x width) xoff1) line-y
                  :thickness 1 :color color))))))

; Same deal -- this method is intentionally not on <dylan-mode>
(defmethod line-size
    ((line <dylan-definition-line>) (mode <major-mode>) (window <basic-window>)
     &key :start _start :end _end) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (ignore _start _end)
  (multiple-value-bind (width height) (window-viewport-size window))
  (cond ((window-hide-section-separators? window)
    (values width 0 0))
  (t
    (funcall ; Definition lines are only as wide as the visible part of the screen
    ignore height)
    (multiple-value-bind (fw fh fa fd) (font-metrics window (window-default-font window)))
    (ignore fw fd)
    (let ((height fh)))
    (let ((baseline fa)))
    (values width height baseline))))


;/ Presentations

(defmethod do-cursor-at-position
    ((mode <dylan-mode>) (window <basic-window>) (x <integer>) (y <integer>)) (declare (dylan-results cursor))
  (let ((over-icon? (< x $breakpoint-image-width))))
  (and over-icon? :|default|))

(defmethod do-presentation-at-position
    ((mode <dylan-mode>) (window <basic-window>) (x <integer>) (y <integer>)
     &key (button $left-button) (modifiers 0) (event-type :|press|))
 (declare (dylan-results (presentation (false-or <presentation>))
     (bp (false-or <basic-bp>)) (move-point? <boolean>)))
  (multiple-value-bind (bp dline) (position->bp window x y))
  (let ((line (and bp (bp-line bp)))))
  (let ((over-icon? (and line (< x $breakpoint-image-width)))))
  (let ((dylan-line? (and line (instance? line <dylan-definition-line>)))))
  (multiple-value-bind (sbp ebp) (and (and (and bp (not over-icon?)) (not dylan-line?)) (atom-under-bp bp)))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (dylan-case
    (and over-icon?
    (or menu?
       (and (eq event-type :|release|)
          (not (gesture-matches? $menu-gesture button modifiers))))) =>
      (funcall ; Mouse-right (press) on a breakpoint icon gets a presentation for a menu
      ; Mouse-other (release) on a breakpoint icon also gets a presentation
      ; Strictly speaking, we don't need to return #t as the third value,
      ; but it makes the point-moving behavior more consistent...
      values (make <presentation>
                  :object line :type <dylan-breakpoint>)
             bp t)
    (and dylan-line?
    (or menu?
       (and (eq event-type :|double-click|)
          (gesture-matches? $move-gesture button modifiers)))) =>
      (funcall ; Mouse-right (press) on a dylan line gets a presentation for a menu
      values (make <presentation>
                  :object line :type <dylan-definition-line>)
             bp nil)
    (or (or (not (and sbp ebp))
    (gesture-matches? $move-gesture button modifiers :event-type event-type))
    (gesture-matches? $copy-gesture button modifiers :event-type event-type)) =>
      (funcall ; Copy and move are handled at a lower level...
      values nil bp t)
    (and (and menu? dline) (> x (+ (display-line-width dline) 10))) =>
      (funcall ; Mouse-right (press) on blank area gets a presentation for a menu
      values (make <presentation>
                  :object nil :type <blank-area>)
             bp nil)
    (and (and (or (eq event-type :|press|) (eq event-type :|release|)) sbp) ebp) =>
      (funcall ; If it's a button press or release that is not a copy or move,
      ; give it a presentation as well
      values (make <presentation>
                  :object (make-interval sbp ebp) :type <dylan-atom>)
             bp (not menu?))        ; don't move point if a menu is requested
    otherwise =>
      (funcall ; Everything else just gets a raw BP
      values nil bp t)))


(defclass <dylan-breakpoint> (<object>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-breakpoint>))
(define-domain initialize sealed <dylan-breakpoint>)

(defparameter $cycle-break-gesture (make <gesture>
           :button $left-button :modifiers 0 :event-type :|release|) (declare (dylan-type $cycle-break-gesture <gesture>)))
(defparameter $cycle-trace-gesture (make <gesture>
           :button $left-button :modifiers $shift-key :event-type :|release|) (declare (dylan-type $cycle-trace-gesture <gesture>)))
(defparameter $step-gesture (make <gesture>
           :button $left-button :modifiers $control-key :event-type :|release|) (declare (dylan-type $step-gesture <gesture>)))

(defmethod do-handle-presentation-event
    ((mode <dylan-mode>) (window <basic-window>)
     (line <basic-line>) (type (eql <dylan-breakpoint>))
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)
          (menu-function dylan-breakpoint-menu)) (declare (dylan-results))
  (let ((old-state (line-breakpoint? mode line))))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (when old-state
    (dylan-case
      menu? =>
        (funcall ; Pop up a menu of operations for the breakpoint
        menu-function window mode line :bp bp :x x :y y)
      (gesture-matches? $cycle-break-gesture button modifiers :event-type event-type) =>
        ; Cycle between breakpoint states
        ; Note that we don't ever cycle back to #"none", because
        ; that could easily lose carefully constructed state
        (let ((new-state (dylan-select old-state
                          :|none| => :|enabled-break|
                          :|enabled-break| => :|disabled-break|
                          :|disabled-break| => :|enabled-break|
                          otherwise => nil))))
        (when new-state
          (setf (line-breakpoint? mode line) new-state))
      (gesture-matches? $cycle-trace-gesture button modifiers :event-type event-type) =>
        (let ((new-state :|enabled-trace|)))
        (setf (line-breakpoint? mode line) new-state)
      (gesture-matches? $step-gesture button modifiers :event-type event-type) =>
        (let ((new-state :|step|)))
        (setf (line-breakpoint? mode line) new-state))
    (queue-redisplay window $display-line :line line :index 0 :centering nil)
    (redisplay-window window)))

(defmethod dylan-breakpoint-menu
    ((window <basic-window>) (mode <dylan-mode>) (line <basic-line>)
     &key bp x y) (declare (dylan-results))
  (ignore bp x y)
  ; This is where DylanWorks mode calls out to the environment
  (let ((new-state (choose-from-menu window
                       (vector (vector "Clear" :|none|)
                         (vector "Set Breakpoint" :|enabled-break|)
                         (vector "Step to here" :|step|)
                         (vector "Set Tracepoint" :|enabled-trace|)
                         (vector "Set Profile" :|profile|))
                       :label-key first :value-key second))))
  (when new-state
    (setf (line-breakpoint? mode line) new-state)))


(defclass <dylan-atom> (<object>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-atom>))
(define-domain initialize sealed <dylan-atom>)

(defmethod do-handle-presentation-event
    ((mode <dylan-mode>) (window <basic-window>)
     (atom <basic-interval>) (type (eql <dylan-atom>))
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)
          (menu-function dylan-atom-menu)) (declare (dylan-results))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (dylan-case
    (gesture-matches? $edit-gesture button modifiers :event-type event-type) =>
      (funcall ; Move the point so that the right definition is edited
      move-point! bp :window window)
      ; This is where DylanWorks mode calls out to the environment
      nil
    menu? =>
      ; Pop up a menu of operations for the atom under the mouse
      (with-temporary-selection window bp
        (menu-function window mode atom :bp bp :x x :y y)
      selecter
        (select-atom-under-bp window bp))
    otherwise => nil))

(defmethod dylan-atom-menu
    ((window <basic-window>) (mode <dylan-mode>) (atom <basic-interval>)
     &key bp x y) (declare (dylan-results))
  (ignore atom bp x y)
  (let ((buffer (window-buffer window))))
  (let ((module (and (instance? (buffer-start-node buffer) <dylan-header-node>)
               (node-module-name (buffer-start-node buffer))))))
  (funcall ; This is where DylanWorks mode calls out to the environment
  choose-from-menu window
                   (vector (vector "Edit" :|edit|)
                     (vector "Browse" :|browse|)
                     (vector "Browse Class" :|browse-class|)
                     (vector "Properties" :|properties|))
                   :label-key first :value-key second))


(defmethod do-handle-presentation-event
    ((mode <dylan-mode>) (window <basic-window>)
     (line <dylan-definition-line>) (type (eql <dylan-definition-line>))
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)
          (menu-function dylan-definition-line-menu)) (declare (dylan-results))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (dylan-case
    menu? =>
      (funcall ; Pop up a menu of operations for the atom
      menu-function window mode line :bp bp :x x :y y)
    otherwise => nil))

(defmethod dylan-definition-line-menu
    ((window <basic-window>) (mode <dylan-mode>) (line <dylan-definition-line>)
     &key bp x y) (declare (dylan-results))
  (ignore line bp x y)
  (funcall ; This is where DylanWorks mode calls out to the environment
  choose-from-menu window
                   (vector (vector "Evaluate Definition" :|compile|)
                     (vector "Browse Definition" :|browse|)
                     (vector "Properties" :|properties|))
                   :label-key first :value-key second))


;/ Dylan sectionizer

#|
//---*** Remove when debugging is complete
define constant $debug-sectionizer? :: <boolean> = #f;
define constant $sectionizer-debug-message :: <function>
    = if ($debug-sectionizer?) debug-message else ignore end;
|#

// First break the source container into sections, then fill
// the buffer with section nodes containing those sections
//--- Note that we just ignore the issue of long comments (/* ... */)
//---*** 'sectionize-buffer' methods should maintain identity of sections so
//---*** that other client nodes don't lose when the old sections disappear
(defmethod do-sectionize-buffer
    ((mode <dylan-mode>) (buffer <basic-buffer>))
 (declare (dylan-results (sectionized? <boolean>)))
  ; First split the buffer's lines up into sections
  (let ((container (buffer-source-container buffer))))
  (multiple-value-bind (sections header-section module-line) (split-lines-into-sections mode buffer container))
  (insert-at! sections header-section 0)
  (setf (container-sections container) sections)
  (setf (funcall ; Then fill the buffer with section nodes
  buffer-start-node buffer) nil)
  (setf (buffer-end-node buffer) nil)
  (add-dylan-section-nodes! buffer sections
                           :header-section header-section :module-line module-line)
  #|
  when ($debug-sectionizer?)
    let start-bp   = interval-start-bp(buffer);
    let start-line = start-bp & bp-line(start-bp);
    let end-bp   = interval-end-bp(buffer);
    let end-line = end-bp & bp-line(end-bp);
    // If the following fails, you can add ", verbose?: #t" to get
    // some useful(?) diagnostics.
    dynamic-bind (*buffer* = buffer)
      assert(last-line-from(start-line, in-buffer?: #t, verbose?: #t) == end-line,
             "Buffer line link structure incorrect after sectionize-buffer");
      // If the following fails, you can add ", verbose?: #t" to get
      // some useful(?) diagnostics.
      assert(check-buffer-bps(buffer, verbose?: #t),
             "Buffer BPs incorrect after sectionize-buffer")
    end
  end;
  |#
  t)

;---*** Implement this, make 'do-sectionize-buffer' use it
(defmethod do-sectionize-container
    ((mode <dylan-mode>) (container <basic-source-container>))
 (declare (dylan-results (sectionized? <boolean>))))

(defmethod do-resectionize-section
    ((mode <dylan-mode>) (section <dylan-section>))
 (declare (dylan-results (resectionized? <boolean>)))
  ; The idea here is to examine the current section to see if it needs
  ; to be split into two.  When we split, the existing section gets reused
  ; for whichever part that has the same definition name.  The initial
  ; part of the section might also need to be merged with the previous
  ; section, but we never need to merge with the following section.
  ;---*** This will completely fall over for containerless buffers
  (let ((container (section-container section))))
  (let ((old-sections (container-sections container))))
  (let ((old-index (position old-sections section))) (declare (dylan-type old-index <integer>)))
  ;---*** For debugging only...
  (let ((section-buffers (map node-buffer (section-nodes section)))))
  (multiple-value-bind (sections header-section module-line) (split-lines-into-sections mode section container))
  ; We keep the header section separate for now, to make the following
  ; merging easier.  The "screw case" is when we're resectionizing the
  ; header of a buffer, and there are "extra" lines between it and the
  ; first definition.
  (let ((n-sections (+ (size sections) (cond (header-section 1) (t 0))))) (declare (dylan-type n-sections <integer>)))
  (assert (not (eq n-sections 0))
         "Resectionizing the section resulted in no sections")
  (let ((resectionized? (> n-sections 1))) (declare (dylan-type resectionized? <boolean>)))
  (local (local-method assign-section
            ((first-line <basic-line>) (section <basic-section>))
          (loop for line = first-line then line-next (line) ,
               :until ~ line do
            (setf (line-section line) section))))
  ; The 'sections' we've got back (not including the one we passed in) are
  ; in a temporary container, so now we must move them into 'container'.
  ; If the first new section, after any header, has no defining-line,
  ; merge it into:
  ;  (a) the section preceding 'section', unless that section is a
  ;      header section (or 'header-section' is non-#f); otherwise...
  ;  (b) the following section (the next in 'sections', or the section
  ;      following 'section'), if there is one; otherwise...
  ;  (c) uh, don't bother merging it, just exit this loop.
  ; Loop until the new first section after merging has a defining-line.
  ;--- Can we go around this loop more than once?
  (let ((first-section (element sections 0 :default nil))) (declare (dylan-type first-section (false-or <basic-section>))))
  (block return
    (loop while (and first-section (not (section-defining-line first-section))) do
      (local (local-method merge-sections!
                ((section1 <basic-section>) (section2 <basic-section>)
                 (into <basic-section>)) (declare (dylan-results))
              (multiple-value-bind (start1 end1 start2 end2) (values (section-start-line section1) (section-end-line section1)
                         (section-start-line section2) (section-end-line section2)))
              (let ((from (cond ((eq into section1) section2) (t section1)))) (declare (dylan-type from <basic-section>)))
              (assert (and (and (and start1 end1) start2) end2)
                     "There's an empty section while merging sections")
              (funcall ; Move all the lines in 'from' to 'into'
              assign-section (section-start-line from) into)
              (setf (line-next end1) start2)
              (setf (line-previous start2) end1)
              (setf (section-start-line into) start1)
              (setf (section-end-line into) end2)
              ; Update the start/end BPs of any nodes using these sections
              (loop for node :: <basic-node> in section-nodes (section1) do
                (move-bp! (interval-end-bp node) end2 (line-length end2))
                (setf (node-section node) into))
              (loop for node :: <basic-node> in section-nodes (section2) do
                (move-bp! (interval-start-bp node) start1 (line-length start1))
                (setf (node-section node) into))
              (setf (%n-lines into) nil)))
      (cond ((and (not (eq old-index 1)) (not header-section))
        ; Case (a): merge into the preceding section
        ; 'old-index ~== 1' ensures we don't merge into the header section
        (let ((into (aref old-sections (- old-index 1)))) (declare (dylan-type into <basic-section>)))
        (merge-sections! into first-section into)
        (remove! sections first-section))
      (t
        (let ((next-section (or (element sections 1 :default nil)
            (element old-sections (+ old-index 1) :default nil)))))
        (cond (next-section
          ; Case (b): merge into the following section
          (let ((next-section-start-line (section-start-line next-section))))
          (let ((dylan-definition-line (cond ((instance? next-section-start-line <dylan-definition-line>)
                (remove-line! next-section next-section-start-line)
                (setf (funcall ;---*** Following line is temporary until 'remove-line!' does it
                line-section next-section-start-line) nil)
                next-section-start-line)
              (t
                nil)))))
          (merge-sections! first-section next-section next-section)
          (when dylan-definition-line
            (add-line! next-section dylan-definition-line :after :|start|))
          (remove! sections first-section))
        (t
          (funcall ; Case (c): there's no possible following section, so don't merge
          return)))))
      (setf first-section (element sections 0 :default nil))))
  ; Now insert the header with the rest of the sections.
  (when header-section
    (insert-at! sections header-section 0))
  (let ((first-section (element sections 0 :default nil))))
  (cond (first-section
    ; Assign all the lines in the first new section (NB: which new
    ; section is first may just have changed) to the original 'section',
    ; effectively "overwriting" the lines which were there before.
    (let ((start-line (section-start-line first-section))) (declare (dylan-type start-line <basic-line>)))
    (let ((end-line (section-end-line first-section))) (declare (dylan-type end-line <basic-line>)))
    (setf (section-start-line section) start-line)
    (setf (section-end-line section) end-line)
    ; 'first-section' was newly created by 'split-lines-into-sections', so
    ; it doesn't yet have any section nodes for us to worry about.
    ; Update the start and end BPs of any nodes using the existing section
    (loop for node :: <basic-node> in section-nodes (section) do
      (move-bp! (interval-start-bp node) start-line 0)
      (move-bp! (interval-end-bp node) end-line (line-length end-line)))
    (funcall ;---*** What about any moving BPs?
    assign-section (section-start-line first-section) section)
    (setf (section-defining-line section) (section-defining-line first-section))
    (setf (%signature section) (%signature first-section))
    (setf (%n-lines section) nil)
    (funcall ;---*** Fix up 'window-initial-line' like 'remove-line!' does?
    remove! sections first-section)
    ; Remove the remaining sections from their temporary container
    ; and add them into the existing container, after 'section'.  Also
    ; add nodes to every buffer where the original section was visible.
    (let ((first-section (element sections 0 :default nil))))
    (when first-section
      (let ((after-section section)) (declare (dylan-type after-section <basic-section>)))
      (loop for section :: <basic-section> in sections do
        (setf (section-container section) nil)        (funcall ; this is how we remove it...
        add-section! container section :after after-section)
        (setf after-section section))
      (loop for node :: <basic-node> in section-nodes (section) do
        (let ((buffer (node-buffer node))))
        (when buffer
          (add-dylan-section-nodes! buffer sections
                                   :after (section-node section :buffer buffer))))))
  (t
    (funcall ; The contents of the original 'section' have all been merged into
    ; other sections, so we must dispose of 'section'.
    remove-section! (section-container section) section)
    (loop for node :: <basic-node> in section-nodes (section) do
      (let ((buffer (node-buffer node))))
      (when buffer
        (remove-node! buffer node)))))
  #|
  when ($debug-sectionizer?)
    for (buffer :: false-or(<basic-buffer>) in section-buffers)
      when (buffer)
        let start-bp   = interval-start-bp(buffer);
        let start-line = start-bp & bp-line(start-bp);
        let end-bp     = interval-end-bp(buffer);
        let end-line   = end-bp & bp-line(end-bp);
        // If the following fails, you can add ", verbose?: #t" to get
        // some useful(?) diagnostics.
        dynamic-bind (*buffer* = buffer)
          assert(last-line-from(start-line, in-buffer?: #t, verbose?: #t) == end-line,
                 "Buffer line link structure incorrect after resectionize-section");
          // If the following fails, you can add ", verbose?: #t" to get
          // some useful(?) diagnostics.
          assert(check-buffer-bps(buffer, verbose?: #t),
                 "Buffer BPs incorrect after sectionize-section")
        end
      end
    end
  end;
  |#
  resectionized?)


(defparameter *show-dylan-definition-lines?* t (declare (dylan-type *show-dylan-definition-lines?* <boolean>)))

(defmethod split-lines-into-sections
    ((mode <dylan-mode>) (line-source (type-union <basic-buffer> <basic-section>))
     (container <basic-source-container>))
 (declare (dylan-results (sections <stretchy-object-vector>)
     (header-section (false-or <basic-section>)) (module-line (false-or <basic-line>))))
  (let ((sectionizing-buffer? (instance? line-source <buffer>))) (declare (dylan-type sectionizing-buffer? <boolean>)))
  (let ((starts-in-header? (or sectionizing-buffer? (eq line-source (first (container-sections container)))))) (declare (dylan-type starts-in-header? <boolean>)))
  #|
  $sectionizer-debug-message
    ("sectionizing-buffer? == %=; starts-in-header? == %=",
     sectionizing-buffer?, starts-in-header?);
  |#
  (unless sectionizing-buffer?
    (assert (eq (section-container line-source) container)
           "The section %= is not in the correct container" line-source))
  ; We assume that the lines in the interval are all in the same section,
  ; in which case the container provided should contain that section, and
  ; we will create our new sections in a temporary container, and move them
  ; back to the existing container afterwards.  Or, we are to ignore which
  ; section the lines are in, in which case we put them in new sections
  ; which have the given container (without needing to be moved).
  (unless sectionizing-buffer?
    (setf container (make <flat-file-source-container>
                      :pathname "*temporary dylan container*")))
  ; First pick out the header and make a header section, collecting
  ; the remaining lines for use downstream.
  (let ((sections (make <stretchy-vector>))) (declare (dylan-type sections <stretchy-object-vector>)))
  (let ((lines (make <stretchy-vector>))) (declare (dylan-type lines <stretchy-object-vector>)))
  (let ((header-lines (make <stretchy-vector>))) (declare (dylan-type header-lines <stretchy-object-vector>)))
  (let ((header-section nil)) (declare (dylan-type header-section (false-or <basic-section>))))
  (let ((module-line nil)) (declare (dylan-type module-line (false-or <basic-line>))))
  ; 'collect' will be bound to 'collect-header-line' then later 'collect-line'
  (let ((collect identity)) (declare (dylan-type collect <function>)))
  (local (local-method collect-line ((line <line>))
          (add! lines line))
        (local-method collect-header-line ((line <line>))
          (add! header-lines line)
          (when (text-line? line)        ; no funny stuff in the header, please
            (when (equal (line-length line) 0)
              (setf collect collect-line)
              #|
              $sectionizer-debug-message
                ("Header lines:\n%=",
                 if (empty?(header-lines)) "_None_"
                 else reduce1(concatenate, map(curry(as, <string>), header-lines))
                 end);
              |#
            ))))
  (setf collect (cond (starts-in-header? collect-header-line) (t collect-line)))
  ; We have to make sure that we catch and safely dispose of any
  ; <dylan-definition-line>s, because node start/end BPs may point to them
  (let ((old-definition-lines (make <stretchy-vector>))) (declare (dylan-type old-definition-lines <stretchy-object-vector>)))
  (do-lines (lambda (line si ei last?)
             (ignore si ei last?)
             (cond ((instance? line <dylan-definition-line>)
               (funcall ; Must remove these _later_, or we may confuse 'do-lines'
               add! old-definition-lines line))
             (t
               (funcall ; 'collect' is either 'collect-header-line' or 'collect-line'
               collect line)))) line-source
           :skip-test nil)
  (loop for line :: <dylan-definition-line> in old-definition-lines do
    (remove-line! (line-section line) line)
    #|
    $sectionizer-debug-message("Discarded definition-line")
    |#
  )
  #|
  $sectionizer-debug-message
    ("Lines:\n%=",
     if (empty?(lines)) "_None_"
     else reduce1(concatenate, map(curry(as, <string>), lines)) end);
  |#
  (local (local-method assign-section
            ((lines <stretchy-object-vector>)
             (start-index <integer>) (end-index <integer>)
             (section <basic-section>))
          (let ((prev-line nil)) (declare (dylan-type prev-line (false-or <basic-line>))))
          (loop for i :: <integer> from start-index to end-index do
            (let ((line (aref lines i))) (declare (dylan-type line <basic-line>)))
            (when prev-line
              (setf (line-next prev-line) line))
            (setf (line-previous line) prev-line)
            (setf (line-section line) section)
            (setf prev-line line))
          (setf (line-next (aref lines end-index)) nil)))
  (unless (empty? header-lines)
    (let ((si 0)) (declare (dylan-type si <integer>)))
    (let ((ei (- (size header-lines) 1))) (declare (dylan-type ei <integer>)))
    (let ((start-line (aref header-lines si))) (declare (dylan-type start-line <basic-line>)))
    (let ((end-line (aref header-lines ei))) (declare (dylan-type end-line <basic-line>)))
    (setf module-line (find-module-line header-lines))
    (let ((dylan-section (make <dylan-section>
             :container container
             :start-line start-line
             :end-line end-line
             :defining-line (first header-lines)))) (declare (dylan-type dylan-section <basic-section>)))
    (setf header-section dylan-section)
    (assign-section header-lines si ei header-section)
    #|
    $sectionizer-debug-message
      ("Header section:\n%=\n", as(<string>, header-section))
    |#
  )
  (unless (empty? lines)
    ; Now sectionize the rest of the lines in the file as follows:
    ;  - Set _this-start_ to the first 'define' form
    ;  - Loop doing
    ;    - Set _next-start_ to the next 'define' form
    ;    - Back up from _next-start_ to the last non-blank,
    ;      non-comment line, setting _this-end_
    ;    - The section runs from _prev-end_ to _this-end_,
    ;      with the defining line at _this-start_
    ;    - Set _this-start_ to _next-start_, and _prev-end_
    ;      to _this-end_, and loop
    (local (local-method collect-section
              ((si <integer>) (ei <integer>) (defining-line (false-or <basic-line>)))
           (declare (dylan-results (section <basic-section>)))
            (let ((start-line (aref lines si))) (declare (dylan-type start-line <basic-line>)))
            (let ((end-line (aref lines ei))) (declare (dylan-type end-line <basic-line>)))
            (let ((section (make <dylan-section>
                               :container container
                               :start-line start-line
                               :end-line end-line
                               :defining-line defining-line))))
            (assign-section lines si ei section)
            (add! sections section)
            section))
    (block break
      (let ((prev-end -1)))
      (let ((this-start (find-defining-line lines 0))))
      (let ((final (- (size lines) 1))))
      (cond ((not this-start)
        ; Only one section in the rest of the interval
        (let ((section (collect-section 0 final nil))))
        (funcall #|
        $sectionizer-debug-message
          ("Only one, non-definition section:\n%=\n",
           as(<string>, section));
        |#
        break))
      (t
        (when (and (not sectionizing-buffer?) (>= this-start 1))
          ; Grab any initial "extra" lines by looking backwards from
          ; this-start with 'find-non-blank-line'.  They get their own
          ; section with no defining-line, but they'll be moved later,
          ; in 'do-resectionize-section'.
          (let ((this-end (find-non-blank-line lines (- this-start 1)))))
          (when this-end
            (setf prev-end (- this-end 1))
            (let ((section (collect-section 0 prev-end nil))))
            #|
            $sectionizer-debug-message
              ("'Extra' section:\n%=\n", as(<string>, section))
            |#
          ))
        (loop while t do
          ; Despite its name, 'find-non-blank-line' can point to a blank line!
          ; Try to make sure that blank lines after this section end up at the
          ; end of this section, not at the beginning of the next one.
          (let ((next-start (find-defining-line lines (+ this-start 1)))))
          (let ((non-blank (and next-start (find-non-blank-line lines (- next-start 1))))))
          (let ((this-end (cond ((and non-blank (line-empty? (aref lines non-blank))) non-blank)
                           (non-blank (- non-blank 1))
                           (t final)))))
          (let ((section (collect-section (+ prev-end 1) this-end (aref lines this-start)))))
          ; Add section header line if requested
          (when *show-dylan-definition-lines?*
            (let ((diagram (make <dylan-definition-line>))))
            (add-line! section diagram :after :|start|))
          #|
          $sectionizer-debug-message
            ("Next section:\n%=\n", as(<string>, section));
          |#
          (cond (next-start
            (setf this-start next-start)
            (setf prev-end this-end))
          (t
            (break))))))))
  (funcall ; Note that 'sections' does not contain 'header-section'
  values sections header-section module-line))

(defmethod add-dylan-section-nodes!
    ((buffer <basic-buffer>) (sections <stretchy-object-vector>)
     &key (header-section (false-or <section>)) (module-line (false-or <line>))
          (after (false-or <node>))) (declare (dylan-results))
  (loop for section :: <basic-section> in sections do
    (let ((start-bp (make <bp>
             :line (section-start-line section) :index 0
             :buffer buffer))))
    (let ((end-bp (make <bp>
             :line (section-end-line section) :index (line-length (section-end-line section))
             :buffer buffer
             :moving? t))))
    (let ((node (cond ((eq section header-section)
          (let ((module-name (and module-line
              (trim-whitespace (copy-sequence (line-contents module-line) :start 8))))))
          (make <dylan-header-node>
               :start-bp start-bp :end-bp end-bp
               :section header-section
               :module-name (and module-name (as-lowercase module-name))))
        (t
          (make <dylan-definition-node>
               :start-bp start-bp :end-bp end-bp
               :section section))))))
    (funcall ; Our caller may be adding this section to more than one buffer by
    ; calling us repeatedly, so we must preserve existing section-nodes
    push! (section-nodes section) node)
    (cond (after
      (add-node! buffer node :after after)
      (setf after node))
    (t
      (add-node! buffer node)))))


#|
//---*** Remove when debugging is complete
define function last-line-from
    (line :: <line>,
     #key in-buffer? :: <boolean> = #f, verbose? :: <boolean> = #f)
 => (last-line :: false-or(<line>))
  // Follow the line-next chain from line, until we hit #f,
  // returning the last line we saw.  Also check that
  // previous(next(line)) == line (when next(line) ~== #f), i.e. that
  // next and previous pointers match up.
  let (next, previous)
    = if (in-buffer?)
        values(rcurry(line-next-in-buffer, *buffer*),
               rcurry(line-previous-in-buffer, *buffer*))
      else
        values(line-next, line-previous)
      end;
  block(return)
    for (this = line then next(this),
         until: ~next(this))
      when (verbose?)
        $sectionizer-debug-message("this = %=", line-contents(this));
      end;
      unless(previous(next(this)) == this)
        when (verbose?)
          $sectionizer-debug-message
            ("this.next = %=, this.next.previous = %=",
             line-contents(this.next), line-contents(this.next.previous));
        end when;
        return(#f);
      end;
    finally this
    end for
  end
end function;

//---*** Remove when debugging is complete
define function check-buffer-bps
    (buffer :: <basic-buffer>, #key verbose? :: <boolean> = #f)
 => (okay? :: <boolean>)
  block(return)
    // Check that the node-{start,end}-bps are indeed at the start/end
    // of lines which have no line-{previous,next}.
    for (node = buffer-start-node(buffer) then node-next(node),
         until: ~node)
      when (verbose?)
        $sectionizer-debug-message("node: %=", node.node-definition-name);
      end when;
      let start-bp = interval-start-bp(node);
      let start-line = bp-line(start-bp);
      let start-index = bp-index(start-bp);
      let end-bp = interval-end-bp(node);
      let end-line = bp-line(end-bp);
      let end-index = bp-index(end-bp);
      unless
          ( ~line-previous(start-line) & start-index == 0
          & ~line-next(end-line) & end-index == line-length(end-line)
          & ~moving-bp?(start-bp) & moving-bp?(end-bp)
          & ~simple-bp?(start-bp) & ~simple-bp?(end-bp))
        when (verbose?)
          ~line-previous(start-line)
            | $sectionizer-debug-message("start line has a previous line");
          start-index == 0
            | $sectionizer-debug-message("start index not == 0");
          ~line-next(end-line)
            | $sectionizer-debug-message("end line has a next line");
          end-index == line-length(end-line)
            | $sectionizer-debug-message
                ("end index %= not == line length %=", end-index,
                 line-length(end-line));
          ~moving-bp?(start-bp)
            | $sectionizer-debug-message("start BP is a <moving-bp>");
          moving-bp?(end-bp)
            | $sectionizer-debug-message("end BP is not a <moving-bp>");
          ~simple-bp?(start-bp)
            | $sectionizer-debug-message("start BP is not a <permanent-bp>");
          ~simple-bp?(end-bp)
            | $sectionizer-debug-message("end BP is not a <permanent-bp>");
        end when;
        return(#f);
      end unless;
    end for;

    // Check that all line-bps are moving-bps, that they're on the
    // right line and that their indices are in range for the line
    // they're on.
    do-lines
      (method (line, si, ei, last?)
         ignore(si, ei, last?);
         for (bp :: <basic-bp> in line-bps(line))
           let _line = bp-line(bp);
           let _index = bp-index(bp);
           unless (moving-bp?(bp) & _line == line
                     & 0 <= _index & _index <= line-length(line))
             when (verbose?)
               moving-bp?(bp)
                 | $sectionizer-debug-message("line BP is not a <moving-bp>");
               _line == line
                 | $sectionizer-debug-message("line BP is on wrong line");
               0 <= _index
                 | $sectionizer-debug-message("line BP has index < 0");
               _index <= line-length(line)
                 | $sectionizer-debug-message("line BP has index > line length");
             end when;
             return(#f);
           end unless;
         end for;
       end method, buffer);

    // If we got this far, everything's okay.
    #t
  end;
end function;
|#

// Search forward for the "Module:" line
(defmethod find-module-line
    ((header-lines <vector>)) (declare (dylan-results (module-line (false-or <basic-line>))))
  (block return
    (loop for line in header-lines do
      (when (text-line? line)
        (let ((length (line-length line))))
        (let ((contents (line-contents line))))
        (when (and (> length 7) (string-equal? contents "Module:" :end1 7))
          (return line))))
    (values nil nil)))

; Search forward for a line starting with 'define' or 'begin',
; returning the index of that line
(defmethod find-defining-line
    ((lines <vector>) (index <integer>)) (declare (dylan-results (line (false-or <integer>))))
  (block return
    (let ((n-lines (size lines))) (declare (dylan-type n-lines <integer>)))
    (loop for i :: <integer> from index below n-lines do
      (let ((line (aref lines i))))
      (when (text-line? line)
        (let ((length (line-length line))))
        (let ((contents (line-contents line))))
        #|
        $sectionizer-debug-message
          ("Seeking define line at line %=/%=: %=", i, n-lines, contents);
        |#
        (when (or (and (> length 6) (string-equal? contents "define" :end1 6))
                ; '>=' because 'begin' might stand alone on this line
              (and (>= length 5) (string-equal? contents "begin" :end1 5)))
          (funcall #|
          $sectionizer-debug-message
            ("Found define line at line %=/%=", i, n-lines);
          |#
          return i))))
    nil))

; Search backward for a non-blank, non-comment line,
; returning the index of the following line
(defmethod find-non-blank-line
    ((lines <vector>) (index <integer>)) (declare (dylan-results (line (false-or <integer>))))
  (block return
    (loop while (>= index 0) do
      (let ((line (aref lines index))))
      (when (text-line? line)
        (let ((length (line-length line))))
        (let ((contents (line-contents line))))
        (let ((bp (find-key contents
                          (lambda (ch) (not (whitespace-char? ch))) :failure length))))
        (when (and (> (- length bp) 2)
              (not (string-equal? contents "//" :start1 bp :end1 (+ bp 2))))
          (return (+ index 1))))
      (setf index (- index 1)))
    nil))


;/ Dylan parsing

(defmethod do-relevant-function-interval
    ((mode <dylan-mode>) (bp <basic-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (interval (false-or <basic-interval>))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  ; First try to find the atom right under the point
  (let ((sbp (cond ((eq (atom-syntax (bp-character-before bp)) $atom-delimiter)
              (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
            (t
              (move-over-atoms bp -1 :interval node))))))
  (let ((ebp (move-over-atoms sbp 1 :interval node))))
  (cond ((equal (bp-character-before sbp) #\.)
    (make-interval sbp ebp :in-order? t))
  (t
    (let ((lbp (move-over-lists (move-over-lists ebp 1 :interval node) -1 :interval node))))
    (unless (equal (bp-character lbp) #\()
      (setf ; If that atom doesn't start a function call, move backwards until
      ; we find what might be a function call, and pick _that_ atom
      sbp (decrement-bp! (backward-until sbp (vector #\() :interval node)))
      (setf sbp (move-over-atoms sbp -1 :interval node))
      (setf ebp (move-over-atoms sbp 1 :interval node)))
    (make-interval sbp ebp :in-order? t))))


(defmethod do-atom-under-bp
    ((mode <dylan-mode>) (bp <basic-bp>))
 (declare (dylan-results (sbp <basic-bp>) (ebp <basic-bp>)))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (let ((sbp (cond ((eq (atom-syntax (bp-character-before bp)) $atom-delimiter)
               (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
             (t
               (move-over-atoms bp -1 :interval node))))))
  (let ((ebp (move-over-atoms sbp 1 :interval node))))
  ; Some characters are magic at the beginning of an atom
  ; Skip them, unless the user is right on top of one
  (when (and (not (equal bp sbp))
        (member? (bp-character sbp) (vector #\+ #\- #\~ #\? #\/)))
    (increment-bp! sbp))
  (values sbp ebp))

(defmethod do-move-over-expressions
    ((mode <dylan-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (funcall ;---*** Do this for real
  move-over-lists bp n :fixup? fixup? :interval interval))

(defmethod do-move-up-or-down-expressions
    ((mode <dylan-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (funcall ;---*** Do this for real
  move-up-or-down-lists bp n :fixup? fixup? :interval interval))


;/ Dylan signatures

(defmethod compute-file-signatures
    ((pathname <pathname>) &key (editor (frame-editor *editor-frame*))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buffer (false-or <basic-buffer>))))
  ; Read the file into a buffer (sectionizing it in the process),
  ; then compute the signatures for the file buffer
  (let ((buffer (or (find-buffer-from-pathname editor pathname)
      (do-find-file editor pathname :direction :|input|)))))
  (and buffer (compute-buffer-signatures buffer))
  buffer)

(defmethod compute-buffer-signatures
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (buffer <basic-buffer>)))
  (let ((container (buffer-source-container buffer))))
  (when container
    (do compute-section-signature (container-sections container)))
  buffer)

(defmethod compute-section-signature
    ((section <basic-section>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (signature (false-or <dylan-signature>))))
  nil)

(defmethod compute-section-signature
    ((section <dylan-section>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (signature (false-or <dylan-signature>))))
  (let ((start-line (section-defining-line section))))
  (let ((end-line (section-end-line section))))
  (let ((signature (when start-line
        (let ((contents (line-contents start-line))))
        (let ((length (line-length start-line))))
        (dylan-case
          (string-equal? contents "define" :start1 0 :end1 (min length 6)) =>
            (let ((interval (make-interval (line-start start-line) (line-end end-line) :in-order? t))))
            (let ((stream (make <interval-stream> :interval interval :direction :|input|))) (declare (dylan-type stream <interval-stream>)))
            (block
              (parse-dylan-signature stream)
            (dylan-cleanup
              (close stream)))
          (string-equal? contents "begin" :start1 0 :end1 (min length 5)) =>
            (make <dylan-signature>
                 :type :|top-level-form| :name "begin ... end")
          otherwise =>
            nil)))))
  (setf (%signature section) signature)
  signature)


(defclass <dylan-signature> (<object>) ((dylan-slot
  sealed constant slot signature-type :: <symbol> ,
    :required-init-keyword :type) (dylan-slot
  sealed constant slot signature-name :: <string> ,
    :required-init-keyword :name) (dylan-slot
  sealed constant slot signature-parameters :: <vector> = #[] ,
    :init-keyword :parameters)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dylan-signature>))
(define-domain initialize sealed <dylan-signature>)

; Note that all definitions whose type is #"top-level-form" will compare as
; equal, meaning that such forms will need to be disambiguated at a higher
; level, e.g., by comparing the text of sections
(defmethod =
    ((s1 <dylan-signature>) (s2 <dylan-signature>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (equal? <boolean>)))
  (and (and (equal (signature-type s1) (signature-type s2))
  (equal (signature-name s1) (signature-name s2)))
  (equal (signature-parameters s1) (signature-parameters s2))))

(defmethod token-terminator?
    ((ch <byte-character>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (true? <boolean>)))
  (or (or (or (or (or (or (or (or (or (any-whitespace-char? ch)
  (eq ch #\,)) (eq ch #\;)) (eq ch #\.))
  (eq ch #\()) (eq ch #\))) (eq ch #\[)) (eq ch #\])) (eq ch #\{)) (eq ch #\})))

(defmethod parse-dylan-signature
    ((stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (signature (false-or <dylan-signature>))))
  (let ((buffer (make <stretchy-vector>))) (declare (dylan-type buffer <stretchy-object-vector>)))
  (let ((params (make <stretchy-vector>))) (declare (dylan-type params <stretchy-object-vector>)))
  (local (local-method skip-whitespace () (declare (dylan-results))
          (loop while (any-whitespace-char? (peek stream :on-end-of-stream #\Null)) do
            (read-element stream)))
        (local-method next-name () (declare (dylan-results (name <string>)))
          (skip-whitespace)
          (setf (size buffer) 0)
          (block return
            (loop for ch = read-element (stream , :on-end-of-stream nil)
                   then read-element (stream , :on-end-of-stream nil) do
              (dylan-case
                (not ch) =>
                  (return (as <string> buffer))
                (eq ch #\\) =>
                  (add! buffer (read-element stream :on-end-of-stream #\Null))
                (token-terminator? ch) =>
                  (cond ((equal (size buffer) 0)
                    (add! buffer ch))
                  (t
                    (unread-element stream ch)))
                  (return (as <string> buffer))
                otherwise =>
                  (add! buffer ch)))))
        (local-method next-token () (declare (dylan-results (token <symbol>)))
          (as <symbol> (next-name))))
        (funcall ; The idea is to parse simple type expressions such as '<integer>',
        ; 'false-or(<integer>)', 'one-of(#t, #f)', etc.
        ;---*** We need to do a better job than this...
        next-expression format-string :: <string>) (=> expression :: <string>)
          (let ((name (next-name))))
          (let ((more "")))
          (skip-whitespace)
          (when (eq (peek stream :on-end-of-stream nil) #\()
            ; If this token starts a function call, pick up the arguments
            (let ((bp1 (stream-position stream))))
            (let ((bp2 (move-over-lists bp1 1 :fixup? nil))))
            (when bp2
              (let ((interval (make-interval bp1 bp2 :in-order? t))))
              (setf more (as <string> interval))
              (setf (stream-position stream) (increment-bp! bp2))))
          (format-to-string format-string (concatenate name more)))
  (local (local-method parse-function-parameters () (declare (dylan-results (parameters <vector>)))
          (cond ((not (eq (next-token) :|(|))
            (vector))
          (t
            (setf (size params) 0)
            (block break
              (loop while t do
                ; The next token should be either a parameter name or something like #key
                (let ((token (next-token))))
                (when (member? token (vector :|#rest| :|#key| :|#all-keys| :|#next|))
                  (break))
                ; We got a name, get the next token
                (let ((next (next-token))))
                (dylan-case
                  (or (eq next :|,|) (eq next :|)|)) =>
                    (add! params "<object>")
                  (eq next :|::|) =>
                    (add! params (next-expression "%s"))
                    (setf next (next-token))
                  (eq next :|==|) =>
                    (add! params (next-expression "singleton(%s)"))
                    (setf next (next-token)))
                (unless (eq next :|,|)
                  (break))))
            (as <simple-object-vector> params))))
        (local-method parse-domain-parameters () (declare (dylan-results (parameters <vector>)))
          (cond ((not (eq (next-token) :|(|))
            (vector))
          (t
            (setf (size params) 0)
            (block break
              (loop while t do
                (add! params (next-expression "%s"))
                (let ((next (next-token))))
                (unless (eq next :|,|)
                  (break))))
            (as <simple-object-vector> params)))))
  ; We should be looking at a defining form, but if we're not,
  ; just give up and don't return a signature
  (when (eq (next-token) :|define|)
    (block return
      (loop while t do
        (let ((token (next-token))))
        (dylan-select token
          :|library| , :|module| , :|interface| , :|protocol| , :|macro| =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name))
          :|class| , :|frame| =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name))
          :|generic| =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name
                        :parameters (parse-function-parameters)))
          :|function| , :|method| =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name
                        :parameters (parse-function-parameters)))
          :|domain| =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name
                        :parameters (parse-domain-parameters)))
          :|sealed| , :|open| , :|primary| , :|free| , :|abstract| , :|concrete| ,
          :|sideways| , :|thread| , :|atomic| ,
          :|inline| , :|inline-only| , :|may-inline| , :|default-inline| , :|not-inline| =>
            nil
          otherwise =>
            (let ((name (next-name))))
            (return (make <dylan-signature>
                        :type token :name name))))))) parse-dylan-signature


;/ Dylan comments and indentation

(defmethod do-insert-comment
    ((mode <dylan-mode>) (line <basic-line>) &key column)
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (cond (column
    ;--- This should attempt to insert the comment at the given column
    (let ((bp (line-end line))))
    (insert-moving! bp "	// "))
  (t
    (let ((bp (line-start line))))
    (insert-moving! bp "// "))))

(defmethod do-comment-region
    ((mode <dylan-mode>) (region <basic-interval>) &key comment?) (declare (dylan-results))
  (block return
    (local (local-method comment ((line <basic-line>) si ei last?)
            (ignore last?)
            ; Comment out the line only if the start index is zero and
            ; the end index is not zero
            (when (and (equal si 0) (not (equal ei 0)))
              (insert-into-line line 0 "// ")))
          (local-method uncomment ((line <basic-line>) si ei last?)
            (ignore last?)
            (when (and (equal si 0) (not (equal ei 0)))
              (let ((length (line-length line))))
              (let ((contents (line-contents line))))
              (cond ((and (>= length 3) (string-equal? contents "// " :end1 3))
                (delete-within-line line 0 3))
              (t
                (return))))))
    (do-lines (cond (comment? comment) (t uncomment)) region)))


(defmethod do-indent-line
    ((mode <dylan-mode>) (line <basic-line>))
 (declare (dylan-results (bp (false-or <basic-bp>)) (dx <integer>) (nchars <integer>)))
  (indent-dylan-line mode line))

(defmethod indent-dylan-line
    ((mode <major-mode>) (line <basic-line>) &key definition-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>)) (dx <integer>) (nchars <integer>)))
  (let ((bp1 (line-start line))))
  (let ((bp2 (forward-over bp1 (vector #\Space #\Tab)))))
  (local (local-method insert-indentation!
            ((line <basic-line>) (indentation <integer>))
         (declare (dylan-results (bp <basic-bp>) (nchars <integer>)))
          (cond ((text-line? line)
            (let ((interval (make-interval bp1 bp2 :in-order? t))))
            (let ((old-n (count-characters interval))))
            (let ((new-n (max indentation 0))))
            (delete! interval)
            (let ((spaces (make <byte-string> :size new-n :fill #\Space))))
            (values (insert-moving! bp1 spaces) (- new-n old-n)))
          (t
            (values bp1 0)))))
  (multiple-value-bind (old-indentation new-indentation) (dylan-line-indentation mode line :definition-type definition-type))
  (let ((dx (- new-indentation old-indentation))))
  (cond ((equal dx 0)
    (values bp2 0 0))
  (t
    (multiple-value-bind (bp nchars) (insert-indentation! line new-indentation))
    (values bp nchars dx))))

;---*** We could sure use a better indenter than this!
(defmethod dylan-line-indentation
    ((mode <major-mode>) (line <basic-line>) &key definition-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (old-indentation <integer>) (new-indentation <integer>)))
  (let ((window (frame-window *editor-frame*))) (declare (dylan-type window <basic-window>)))
  (let ((margin (line-margin line mode window))))
  (let ((space-width (string-size window " "))))
  (local (local-method line-indentation
            ((sbp <basic-bp>)) (declare (dylan-results (indentation <integer>)))
          (cond ((text-line? (bp-line sbp))
            (let ((indentation (- (index->position (bp-line sbp) mode window (bp-index sbp)) margin))))
            (floor/ indentation space-width))
          (t
            0)))
        (local-method looking-at?
            ((contents <byte-string>) (_start <integer>) (_end <integer>)
             (string <byte-string>))
         (declare (dylan-results (true? <boolean>)))
          (let ((_end (min (+ _start (size string)) _end))))
          (string-equal? contents string :start1 _start :end1 _end))
        (local-method looking-at-atom?
            ((contents <byte-string>) (_start <integer>) (_end <integer>)
             (string <byte-string>))
         (declare (dylan-results (true? <boolean>)))
          (let ((_end (min (+ _start (size string)) _end))))
          (string-equal? contents string :start1 _start :end1 _end)
          #| & (_end >= size(contents)
                | atom-syntax(contents[_end]) ~= $atom-alphabetic) |#
        )
        (local-method bp-looking-at-call?
            ((bp <basic-bp>) (string <byte-string>))
         (declare (dylan-results (true? <boolean>)))
          (and (bp-looking-at-atom? bp string)
          (progn
              (let ((bp (forward-over! (move-over-atoms bp 1) (vector #\Space #\Tab)))))
              (eq (bp-character bp) #\()))))
  (let ((section (line-section line))))
  (let ((type (or definition-type (section-definition-type section)))))
  (let ((this-bp (line-start line))))
  (let ((this-sbp (forward-over this-bp (vector #\Space #\Tab)))))
  (let ((this-indentation (line-indentation this-sbp))) (declare (dylan-type this-indentation <integer>)))
  (let ((prev-line (line-previous line))))                ; stay within this node
  (let ((prev-bp (and prev-line (line-start prev-line)))))
  (let ((prev-sbp (and prev-bp (forward-over prev-bp (vector #\Space #\Tab))))))
  (let ((prev-indentation (cond (prev-sbp (line-indentation prev-sbp)) (t 0)))) (declare (dylan-type prev-indentation <integer>)))
  (let ((indentation prev-indentation)) (declare (dylan-type indentation <integer>)))
  (block break
    (when (text-line? line)
      (let ((line (bp-line this-sbp))))
      (let ((index (bp-index this-sbp))))
      (let ((length (line-length line))))
      (let ((contents (line-contents line))))
      (local (local-method maybe-hack-function-indentation ()
              (dec! indentation 2)
              (when prev-line
                (let ((l (line-length prev-line))))
                (let ((c (line-contents prev-line))))
                (when (and (>= l 2)
                      (or (and (looking-at? c (- l 2) l ");") (dec! l))
                         (looking-at? c (- l 1) l ")")))
                  (let ((bp (move-over-lists (make-bp prev-line l) -2))))
                  (let ((bp (move-bp! bp (bp-line bp) 0))))
                  (let ((bp (forward-over! bp (vector #\Space #\Tab)))))
                  (unless (or (or (or (or (or (bp-looking-at-call? bp "for")
                          (bp-looking-at-call? bp "while"))
                          (bp-looking-at-call? bp "until"))
                          (bp-looking-at-call? bp "if"))
                          (bp-looking-at-call? bp "when"))
                          (bp-looking-at-call? bp "unless"))
                    (setf indentation (- (line-indentation bp) 2))
                    (break))))))
      (when (or (eq type :|function|) (eq type :|method|)))
      (dylan-case
        (looking-at-atom? contents index length "end") =>
        (maybe-hack-function-indentation)
        (or (looking-at-atom? contents index length "else")
        (looking-at-atom? contents index length "elseif")) =>
          (maybe-hack-function-indentation)
        (or (or (looking-at-atom? contents index length "exception")
        (looking-at-atom? contents index length "cleanup"))
        (looking-at-atom? contents index length "finally")) =>
          (maybe-hack-function-indentation)
        (or (looking-at? contents index length "= ")
        (looking-at? contents index length ":= ")) =>
          (inc! indentation 2)
          (break)
        (looking-at-atom? contents index length "define") =>
          (setf ; 'define' forms always start at the beginning of the line
          indentation 0)
          (break)
        (and (eq type :|class|)
        (or (or (or (or (or (or (looking-at-atom? contents index length "slot")
           (looking-at-atom? contents index length "sealed slot"))
           (looking-at-atom? contents index length "constant slot"))
           (looking-at-atom? contents index length "sealed constant slot"))
           (looking-at-atom? contents index length "open slot"))
           (looking-at-atom? contents index length "virtual slot"))
           (looking-at-atom? contents index length "keyword"))) =>
          (setf indentation 2)
          (break)
        (looking-at? contents index length "=>") =>
          (cond ((eq (bp-line (move-over-lists this-bp -2)) (section-defining-line section))
            (setf ; Assume '=>' at the beginning of the line is for return values
            indentation 1)
            (break))
          (t
            (inc! indentation 2)))
        (and (and (or (eq type :|function|) (eq type :|method|))
        (>= length 2))
        (looking-at? contents (- length 2) length "=>")) =>
          (dec! indentation 2)))
    (when (and prev-line (text-line? prev-line))
      (let ((line (bp-line prev-sbp))))
      (let ((index (bp-index prev-sbp))))
      (let ((length (line-length line))))
      (let ((contents (line-contents line))))
      (when (or (eq type :|function|) (eq type :|method|))
        (when (and (and (>= length 1)
              (looking-at? contents (- length 1) length ","))
              (not (bp-looking-at? (forward-over prev-bp (vector #\Space #\Tab)) "//")))
          ; Comma at the end of a line is probably inside a parameter list,
          ; so indent to one past the enclosing parenthesis
          (let ((pbp (move-up-or-down-lists this-bp -1))))
          (setf indentation (+ (line-indentation pbp) 1))
          (break))
        (let ((l length)))
        (when (and (>= l 2)
              (or (and (looking-at? contents (- l 2) l ");") (dec! l))
                  (looking-at? contents (- l 1) l ")")))
          ; We're probably looking at the end of a function call,
          ; so indent to the same level as the function call
          (let ((bp (move-over-lists (make-bp line l) -2))))
          (let ((bp (move-bp! bp (bp-line bp) 0))))
          (let ((bp (forward-over! bp (vector #\Space #\Tab)))))
          (cond ((or (or (or (or (or (or (or (or (or (or (or (or (or (bp-looking-at-call? bp "for")
              (bp-looking-at-call? bp "while"))
              (bp-looking-at-call? bp "until"))
              (bp-looking-at-call? bp "if"))
              (bp-looking-at-call? bp "when"))
              (bp-looking-at-call? bp "unless"))
              (bp-looking-at-call? bp "block"))
              (bp-looking-at-call? bp "exception"))
              (bp-looking-at-call? bp "select"))
              (bp-looking-at-call? bp "dynamic-bind"))
              (bp-looking-at-call? bp "with-"))
              (bp-looking-at-call? bp "without-"))
              (bp-looking-at-call? bp "iterate"))
              (bp-looking-at-call? bp "collecting"))
            (setf indentation (+ (line-indentation bp) 2)))
          ((bp-looking-at? bp "local method ")
            (setf indentation (+ (line-indentation bp) 8)))
          (t
            (setf indentation (line-indentation bp))
            (when (or (bp-looking-at? bp "= ")
                  (bp-looking-at? bp ":= "))
              (dec! indentation 2))))
          (break))
        (when (and (>= length 2)
              (looking-at? contents (- length 2) length "=>"))
          (funcall ; "=>" at the end of a line is probably for 'case' or 'select'
          inc! indentation 2)))
      (when (looking-at? contents index length "= ")
        (inc! index 2)
        (inc! indentation 2))
      (dylan-case
        (looking-at-atom? contents index length "define") =>
          (inc! indentation 4)
        (looking-at-atom? contents index length "begin") =>
          (inc! indentation 2)
        (or (or (or (looking-at-atom? contents index length "block")
        (looking-at-atom? contents index length "exception"))
        (looking-at-atom? contents index length "cleanup"))
        (looking-at-atom? contents index length "finally")) =>
          (inc! indentation 2)
        (or (looking-at-atom? contents index length "when")
        (looking-at-atom? contents index length "unless")) =>
          (inc! indentation 2)
        (or (or (looking-at-atom? contents index length "if")
        (looking-at-atom? contents index length "else"))
        (looking-at-atom? contents index length "elseif")) =>
          (inc! indentation 2)
        (or (looking-at-atom? contents index length "while")
        (looking-at-atom? contents index length "until")) =>
          (inc! indentation 2)
        (looking-at-atom? contents index length "for") =>
          (inc! indentation 2)
        (looking-at-atom? contents index length "case") =>
          (inc! indentation 2)
        (looking-at-atom? contents index length "select") =>
          (inc! indentation 2)
        (looking-at-atom? contents index length "local method") =>
          (inc! indentation 8)
        (or (or (or (looking-at-atom? contents index length "slot")
        (looking-at-atom? contents index length "sealed slot"))
        (looking-at-atom? contents index length "open slot"))
        (looking-at-atom? contents index length "virtual slot")) =>
          (inc! indentation 2)
        (or (or (funcall ; Special hack for 'with-XXX' macros, etc.
        looking-at? contents index length "with-")
        (looking-at? contents index length "without-"))
        (looking-at-atom? contents index length "dynamic-bind")) =>
          (inc! indentation 2))))
  (values this-indentation indentation))


(define-command dylan-insert-block-end frame
    "Insert an 'end' to close the current block."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (let ((bp1 (point))))
  (let ((line1 (bp-line bp1))))
  (let ((new? (not (line-empty? line1)))))
  (let ((section (line-section (bp-line bp1)))))
  (with-change-recording buffer <paste-change-record> :start-bp bp1
    (multiple-value-bind (name type) (values (section-definition-name section) (section-definition-type section)))
    (let ((bp2 (cond (new? (insert-moving! (line-end line1) #\Newline)) (t (line-start line1))))))
    (let ((line2 (bp-line bp2))))
    (insert-moving! bp2 "end")
    (indent-dylan-line mode line2)
    (move-bp! bp2 line2 (line-length line2))
    (dylan-case
      (or (eq type :|function|) (eq type :|method|)) =>
        (cond ((string-equal? (line-contents line2) "end" :end1 3)
          (funcall ; If we're in a function body and there's no indentation,
          ; insert the "end of definition" frob
          insert-moving! bp2 (format-to-string " %s %s;" (as-lowercase (as <string> type)) name)))
        (t
          ; Take a reasonable guess as to whether to insert a ";"
          (let ((next (line-next line2))))
          (let ((nbp (and next (forward-over! (line-start next) (vector #\Space #\Tab))))))
          (when (and nbp (not (or (or (bp-looking-at? nbp "end")
                        (bp-looking-at? nbp "else"))
                        (bp-looking-at? nbp "elseif"))))
            (insert-moving! bp2 ";"))))
      (eq type :|top-level-form|) =>
        (insert-moving! bp2 ";")
      (and type name) =>
        (funcall ; Not within a function body, always insert the "end of definition" frob
        insert-moving! bp2 (format-to-string " %s %s;" (as-lowercase (as <string> type)) name))
      type =>
        (insert-moving! bp2 (format-to-string " %s;" (as-lowercase (as <string> type))))
      otherwise =>
        nil)
    (move-point! bp2)
    (cond (new?
      ; The following bit is based on 'do-insert-newline'
      (let ((last? (eq line2 (bp-line (interval-end-bp buffer))))))
      (cond (last?
        (queue-redisplay window $display-text :centering 1))
      (t
        (queue-redisplay window $display-blt :line line1 :index 1 :centering 1))))
    (t
      (queue-redisplay window $display-line :line line1 :index 0 :centering 1))))
  (setf (frame-last-command-type frame) :|insert|))


;/ Breakpoints

(defmethod line-breakpoint?
    ((mode <dylan-mode>) (line <basic-line>))
 (declare (dylan-results (state <breakpoint-state>)))
  (let ((type (section-definition-type (line-section line)))))
  (when (or (or (eq type :|function|) (eq type :|method|)) (eq type :|command|))
    (cond ((or (line-empty? line)
        (bp-looking-at? (line-start line) "//"))
      nil)
    (t
      (funcall ;--- This is where DylanWorks mode calls out to the environment
      get-property (line-properties line) :|breakpoint| :default :|none|)))))

(defmethod line-breakpoint?-setter
    ((state <breakpoint-state>) (mode <dylan-mode>) (line <basic-line>))
 (declare (dylan-results (state <breakpoint-state>)))
  (funcall ;--- This is where DylanWorks mode calls out to the environment
  put-property! (line-properties line) :|breakpoint| state)
  state)


;/ Dylan shells

(defclass <dylan-shell-mode> (<shell-mode>) () (declare (dylan-modifiers open)))

(defmethod initialize-major-mode
    ((mode <dylan-shell-mode>) &key (command-set (mode-command-set mode))) (declare (dylan-results))
  (let ((command-set (install-dylan-mode-bindings mode command-set))))
  (next-method mode :command-set command-set))

(progn
  (setf (gethash *keyword->major-mode* :|dylan-shell|) <dylan-shell-mode>))

(defmethod mode-name
    ((mode <dylan-shell-mode>)) (declare (dylan-results (name <byte-string>)))
  "Dylan shell")

(defmethod do-indent-line
    ((mode <dylan-shell-mode>) (line <basic-line>))
 (declare (dylan-results (bp (false-or <basic-bp>)) (dx <integer>) (nchars <integer>)))
  (indent-dylan-line mode line))

(defmethod shell-input-complete?
    ((mode <dylan-shell-mode>)
     (buffer <basic-shell-buffer>) (section <basic-shell-section>))
 (declare (dylan-results (complete? <boolean>) (message (false-or <string>))))
  (funcall ;--- This is where DylanWorks mode decides if there's a complete form
  values t nil))

(defmethod do-process-shell-input
    ((mode <dylan-shell-mode>)
     (buffer <basic-shell-buffer>) (section <basic-shell-section>)
     &key (window (frame-window *editor-frame*))) (declare (dylan-results))
  (ignore window)
  (let ((bp (line-end (section-end-line section)))))
  (queue-redisplay window $display-text)
  (funcall ;--- This is where DylanWorks mode evaluates the form and prints the results
  insert-moving! bp "You wish this worked!
")
  (move-point! bp :window window))

(defparameter *dylan-shell-count* 0 (declare (dylan-type *dylan-shell-count* <integer>)))

(defmethod make-dylan-shell
    (&key name (anonymous? nil)
          (buffer-class <simple-shell-buffer>)
          (major-mode (find-mode <dylan-shell-mode>))
          (section-class <simple-shell-section>)
          (editor (frame-editor *editor-frame*)))
 (declare (dylan-results (buffer <basic-shell-buffer>)))
  (unless name
    (inc! *dylan-shell-count*)
    (setf name (format-to-string "Dylan shell %d" *dylan-shell-count*)))
  (let ((buffer (make-empty-buffer buffer-class
                                 :name name
                                 :major-mode major-mode
                                 :anonymous? anonymous?
                                 :section-class section-class
                                 :editor editor))))
  (setf (shell-buffer-section-class buffer) section-class)
  buffer)


;/ Display within shells

;--- Need a more modular way to do this
(defconstant $prompt-image-width 16 (declare (dylan-type $prompt-image-width <integer>)))
(defconstant $prompt-image-height 16 (declare (dylan-type $prompt-image-height <integer>)))
(defconstant $prompt-image-offset 2 (declare (dylan-type $prompt-image-offset <integer>)))

(defmethod display-line
    ((line <text-line>) (mode <dylan-shell-mode>) (window <basic-window>)
     (x <integer>) (y <integer>)
     &key :start (_start 0) :end (_end (line-length line)) (align-y :|top|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((section (line-section line))))
  (let ((image (dylan-case
                (not (shell-section? section)) =>
                  nil
                (eq line (section-start-line section)) =>
                  $prompt-arrow
                (eq line (section-output-line section)) =>
                  $values-arrow
                otherwise =>
                  nil))))
  (when (and image (equal _start 0))        ; no icon on continuation lines
    (let ((image-y (cond ((eq align-y :|top|) y) (t (+ (- y $prompt-image-height) 2))))))
    (draw-image window (standard-images window image) x (+ image-y $prompt-image-offset)))
  (next-method line mode window (+ x $prompt-image-width) y
              :start _start :end _end :align-y align-y))

(defmethod line-size
    ((line <text-line>) (mode <dylan-shell-mode>) (window <basic-window>)
     &key :start _start :end _end) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (ignore _start _end)
  (multiple-value-bind (width height baseline) (next-method))
  (values (+ width $prompt-image-width) height baseline))

(defmethod position->index
    ((line <text-line>) (mode <dylan-shell-mode>) (window <basic-window>)
     (x <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index <integer>)))
  (let ((x (- x $prompt-image-width))))
  (cond ((< x 0) 0) (t (next-method line mode window x))))

(defmethod index->position
    ((line <text-line>) (mode <dylan-shell-mode>) (window <basic-window>)
     (index <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>)))
  (next-method line mode window index))

(defmethod line-margin
    ((line <text-line>) (mode <dylan-shell-mode>) (window <basic-window>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (margin <integer>)))
  $prompt-image-width)
