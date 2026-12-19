;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Text editing gadgets

; Selection change notifications
(define-protocol <<selection-change-protocol>> <<gadget-protocol>>
  function (execute-text-selection-changed-callback
    gadget :: <abstract-gadget> client id) (=>)
  function (do-execute-text-selection-changed-callback
    gadget :: <abstract-gadget> client id) (=>)
  getter (gadget-text-selection-changed-callback
    gadget :: <abstract-gadget>) (=> callback :: <callback-type>)
  setter (gadget-text-selection-changed-callback-setter
    callback :: <callback-type> gadget :: <abstract-gadget>)
 (=> callback :: <callback-type>))

(defclass <selection-change-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-text-selection-changed-callback :: <callback-type> = nil ,
    :init-keyword :text-selection-changed-callback)) (declare (dylan-modifiers open abstract)))

(defmethod execute-text-selection-changed-callback
    ((gadget <selection-change-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-text-selection-changed-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget))
  (t
    (do-execute-text-selection-changed-callback gadget client id))))

(defmethod do-execute-text-selection-changed-callback
    ((gadget <selection-change-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  nil)


; Protection notifications
(define-protocol <<protected-gadget-protocol>> <<gadget-protocol>>
  function (execute-protection-callback
    gadget :: <abstract-gadget> client id range) (=>)
  function (do-execute-protection-callback
    gadget :: <abstract-gadget> client id range) (=>)
  getter (gadget-protection-callback
    gadget :: <abstract-gadget>) (=> callback :: <callback-type>)
  setter (gadget-protection-callback-setter
    callback :: <callback-type> gadget :: <abstract-gadget>)
 (=> callback :: <callback-type>))

(defclass <protected-gadget-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-protection-callback :: <callback-type> = nil ,
    :init-keyword :protection-callback)) (declare (dylan-modifiers open abstract)))

(defmethod execute-protection-callback
    ((gadget <protected-gadget-mixin>) client id range) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-protection-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget range))
  (t
    (do-execute-protection-callback gadget client id range))))

(defmethod do-execute-protection-callback
    ((gadget <protected-gadget-mixin>) client id range) (declare (dylan-results))
  (ignore client id range)
  nil)


;/ Text gadget protocols and support classes

(defclass <text-gadget> (<value-gadget>) () (declare (dylan-modifiers open abstract)))

(defclass <text-range> (<object>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<text-field-protocol>> <<value-gadget-protocol>>
  getter (gadget-text
    gadget :: <text-gadget>) (=> text :: <string>)
  setter (gadget-text-setter
    text :: <string> gadget :: <text-gadget> &key do-callback?)
 (=> text :: <string>)
  getter (gadget-text-buffer
    gadget :: <text-gadget>) (=> text :: <string>)
  setter (gadget-text-buffer-setter
    text :: <string> gadget :: <text-gadget>)
 (=> text :: <string>)
  function (note-gadget-text-changed
    gadget :: <text-gadget>) (=>)
  function (gadget-text-parser
    type :: <type> text :: <string>) (=> value)
  function (gadget-value-printer
    type :: <type> value) (=> text :: <string>)
  ; Get and set the current selection
  function (text-selection
    gadget :: <text-gadget>) (=> range :: (type-union <text-range> (one-of nil)))
  function (text-selection-setter
    range :: (type-union <text-range> (one-of t nil)) gadget :: <text-gadget>)
 (=> range :: (type-union <text-range> (one-of t nil)))
  ; Return or replace the current selection.  Note that this works
  ; on all sorts of sheets, not just text gadgets
  function (selected-text
    gadget :: <abstract-sheet>) (=> string :: (false-or <string>))
  function (selected-text-setter
    string :: (false-or <string>) gadget :: <abstract-sheet>)
 (=> string :: (false-or <string>))
  function (text-field-modified?
    gadget :: <text-gadget>) (=> modified? :: <boolean>)
  function (text-field-modified?-setter
    modified? :: <boolean> gadget :: <text-gadget>)
 (=> modified? :: <boolean>)
  ; These can be more efficient than using 'gadget-value'
  function (text-field-size
    gadget :: <text-gadget>) (=> size :: <integer>)
  function (text-field-text
    gadget :: <text-gadget> range :: <text-range>)
 (=> string :: (false-or <string>))
  ; Get and set the current caret position
  function (text-caret-position
    gadget :: <text-gadget>) (=> index :: (false-or <integer>))
  function (text-caret-position-setter
    index :: (false-or <integer>) gadget :: <text-gadget>)
 (=> index :: (false-or <integer>))
  ; Mapping indices to caret positions, and vice-versa
  function (character-position
    gadget :: <text-gadget> x y) (=> index :: <integer>)
  function (position-character
    gadget :: <text-gadget> index :: <integer>) (=> x y))


; Default methods for these are no-ops
(defmethod selected-text
    ((sheet <sheet>)) (declare (dylan-results (string (false-or <string>))))
  nil)

(defmethod selected-text-setter
    ((string (false-or <string>)) (sheet <sheet>))
 (declare (dylan-results (string (false-or <string>))))
  string)


(defclass <simple-text-range> (<text-range>) ((dylan-slot
  sealed slot text-range-start :: <integer> ,
    :required-init-keyword :start) (dylan-slot
  sealed slot text-range-end :: <integer> ,
    :required-init-keyword :end)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-text-range>))
(define-domain initialize sealed <simple-text-range>)

(defmethod make
    ((class (eql <text-range>)) &rest initargs &key) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (range <simple-text-range>)))
  (dynamic-extent initargs)
  (apply make <simple-text-range> initargs))

(defclass <active-text-range> (<simple-text-range>) ((dylan-slot
  sealed slot text-range-object = nil ,
    :init-keyword :object)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<active-text-range>))
(define-domain initialize sealed <active-text-range>)


;/ Text gadget state

(defclass <text-gadget-state> (<gadget-state>) ((dylan-slot
  sealed constant slot %state-text ,
    :required-init-keyword :text)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<text-gadget-state>))
(define-domain initialize sealed <text-gadget-state>)

(defmethod gadget-state
    ((gadget <text-gadget>)) (declare (dylan-results (state <text-gadget-state>)))
  (make <text-gadget-state>
       :text (gadget-text gadget)))

(defmethod gadget-state-setter
    ((state <text-gadget-state>) (gadget <text-gadget>))
 (declare (dylan-results (state <text-gadget-state>)))
  (setf (gadget-text gadget) (%state-text state))
  state)


;/ Text gadget classes

; A single-line text editing field
; The callbacks are as follows:
;  - value-changing callback during "casual" typing
;  - value-changed callback when the change is "committed"
;  - activate callback when some sort of activation gesture is seen
; The "commit" and "activation" gestures are defined by the back-end
(defclass <text-field>
    (<bordered-gadget-mixin>
     <action-gadget-mixin>
     <changing-value-gadget-mixin>
     <value-gadget-mixin>
     <text-gadget>
     <basic-gadget>) ((dylan-slot
  ; We maintain the text buffer separately from 'gadget-text' in case
  ; the internal representation is different from the external represenation,
  ; as is the case with Windows multi-line text editors
  slot gadget-text-buffer :: <string> = "" ,
    :init-keyword :text) (dylan-slot
  constant slot gadget-value-type :: <type> = <string> ,
    :init-keyword :value-type) (dylan-slot
  sealed slot text-field-maximum-size :: false-or (<integer>) = nil ,
    :init-keyword :maximum-size)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <text-field>)
     &key (x-alignment :|left|) :case (text-case nil) (auto-scroll? nil))
  (next-method)
  (let ((xa (dylan-select x-alignment
             :|left| => %x_alignment_left
             :|right| => %x_alignment_right
             :|center| , :|centre| => %x_alignment_center))))
  (let ((c (dylan-select text-case
            nil => %text_case_false
            :|lower| => %text_case_lower
            :|upper| => %text_case_upper))))
  (let ((scroll (cond (auto-scroll? %auto_scroll) (t 0)))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %x_alignment_mask))
              (+ (+ xa c) scroll))))

(defconstant $text-field-cases (vector nil :|lower| :|upper|) (declare (dylan-type $text-field-cases <simple-object-vector>)))

(defmethod text-field-case
    ((gadget <text-field>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results text-case))
  (let ((index (ash (logand (gadget-flags gadget) %text_case_mask)
                  -% text_case_shift))))
  (aref $text-field-cases index))

(defmethod text-field-auto-scroll?
    ((gadget <text-field>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (auto-scroll? <boolean>)))
  (equal (logand (gadget-flags gadget) %auto_scroll) %auto_scroll))

(defmethod viewport-fencepost? ((sheet <text-field>)) (declare (dylan-results (true? <boolean>)))
  t)


; Back-ends where 'gadget-text' and 'gadget-text-buffer' use different
; representations should specialize 'gadget-text' and 'gadget-text-setter'
(defmethod gadget-text
    ((gadget <text-gadget>)) (declare (dylan-results (text <string>)))
  (gadget-text-buffer gadget))

(defmethod gadget-text-setter
    ((text <string>) (gadget <text-gadget>) &key (do-callback? nil))
 (declare (dylan-results (text <string>)))
  (setf (gadget-text-buffer gadget) text)
  (when do-callback?
    (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))
  (note-gadget-text-changed gadget)
  (note-gadget-value-changed gadget)
  text)

(defmethod note-gadget-text-changed
    ((gadget <text-gadget>)) (declare (dylan-results))
  nil)


(defmethod gadget-value
    ((gadget <text-gadget>)) (declare (dylan-results value))
  (gadget-text-parser (gadget-value-type gadget) (gadget-text gadget)))

(defmethod do-gadget-value-setter
    ((gadget <text-gadget>) value) (declare (dylan-results))
  (let ((text (gadget-value-printer (gadget-value-type gadget) value))))
  (unless (equal text (gadget-text gadget))
    (setf (gadget-text gadget) text)))


;/ 'accept' and 'present', ha ha ha

(defmethod gadget-text-parser
    ((type (subclass <string>)) (text <string>)) (declare (dylan-results (value <string>)))
  text)

(defmethod gadget-value-printer
    ((type (subclass <string>)) (value <string>)) (declare (dylan-results (text <string>)))
  value)


(defmethod gadget-text-parser
    ((type (subclass <symbol>)) (text <string>)) (declare (dylan-results (value <symbol>)))
  (as <symbol> text))

(defmethod gadget-value-printer
    ((type (subclass <symbol>)) (value <symbol>)) (declare (dylan-results (text <string>)))
  (as <string> value))


(defmethod gadget-text-parser
    ((type (subclass <integer>)) (text <string>)) (declare (dylan-results (value (false-or <integer>))))
  (block
    (multiple-value-bind (value next) (string-to-integer text))
    (and (equal next (size text)) value)
  (dylan-exception <error>
    nil)))

(defmethod gadget-value-printer
    ((type (subclass <integer>)) (value (false-or <integer>))) (declare (dylan-results (text <string>)))
  (cond (value
    (integer-to-string value))
  (t
    "")))


#|
define method gadget-text-parser
    (type :: subclass(<float>), text :: <string>) => (value :: false-or(<float>))
  block ()
    let (value, next) = string-to-float(text);
    next = size(text) & value
  exception (<error>)
    #f
  end
end method gadget-text-parser;

define method gadget-value-printer
    (type :: subclass(<float>), value :: false-or(<float>)) => (text :: <string>)
  if (value)
    float-to-string(value)
  else
    ""
  end
end method gadget-value-printer;
|#


/// Password fields

(defclass <password-field> (<text-field>) () (declare (dylan-modifiers open abstract)))


;/ Multi-line text editors

(define-protocol <<text-editor-protocol>> <<text-field-protocol>>
  getter (text-field-word-wrap?
    gadget :: <text-gadget>) (=> word-wrap? :: <boolean>)
  ; Hacking lines
  function (current-line
    gadget :: <text-gadget>) (=> line :: (false-or <integer>))
  function (line-length
    gadget :: <text-gadget> line :: <integer>) (=> length :: (false-or <integer>))
  function (get-line
    gadget :: <text-gadget> line :: <integer>) (=> line :: (false-or <string>))
  ; Mapping indices to lines, and vice-versa
  function (index-line
    gadget :: <text-gadget> index :: <integer>) (=> line :: (false-or <integer>))
  function (line-index
    gadget :: <text-gadget> line :: <integer>) (=> index :: (false-or <integer>))
  ; Protection
  function (text-range-protected?
    gadget :: <text-gadget> range :: <text-range>) (=> protected? :: <boolean>)
  function (text-range-protected?-setter
    protected? :: <boolean> gadget :: <text-gadget> range :: <text-range>)
 (=> protected? :: <boolean>)
  ; Searching
  function (find-text gadget :: <text-gadget> string :: <string>)
 (=> index :: (false-or <integer>)))

; A multi-line text editing field
(defclass <text-editor>
    (<scrolling-gadget-mixin> <text-field>) ((dylan-slot
  sealed constant slot gadget-lines :: false-or (<integer>) = nil ,        ; i.e., bottomless
    :init-keyword :lines) (dylan-slot
  sealed constant slot gadget-columns :: false-or (<integer>) = nil ,
    :init-keyword :columns) (dylan-slot
  sealed slot text-field-word-wrap? :: <boolean> = t ,
    :init-keyword :word-wrap?)) (declare (dylan-modifiers open abstract)))


;/ "Rich" text editors

(define-protocol <<rich-text-editor-protocol>> <<text-editor-protocol>>
  getter (character-format
    gadget :: <text-gadget>) (=> sd :: (false-or <style-descriptor>))
  ; Set the default character format, or set the format for the indicated range
  setter (character-format-setter
    sd :: (false-or <style-descriptor>) gadget :: <text-gadget>
     &key range :: (false-or <text-range>))
 (=> sd :: (false-or <style-descriptor>))
  getter (paragraph-format
    gadget :: <text-gadget> &key range) (=> paragraph-format)
  setter (paragraph-format-setter
    paragraph-format gadget :: <text-gadget> &key range) (=> paragraph-format))

(defclass <rich-text-editor> (<text-editor>) ((dylan-slot
  sealed slot %paragraph-format = nil ,
    :init-keyword :paragraph-format) (dylan-slot
  sealed slot %word-break-policy = nil ,
    :init-keyword :word-break-policy) (dylan-slot
  sealed slot %line-break-policy = nil ,
    :init-keyword :line-break-policy)) (declare (dylan-modifiers open abstract)))

(defmethod paragraph-format
    ((gadget <rich-text-editor>) &key range) (declare (dylan-results paragraph-format))
  (%paragraph-format ;---*** What to do about the range?
  gadget))

(defmethod paragraph-format-setter
    (paragraph-format (gadget <rich-text-editor>) &key range) (declare (dylan-results paragraph-format))
  (setf (%paragraph-format ;---*** What to do about the range?
  gadget) paragraph-format))


;/ Text changed events

(defclass <text-changing-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-text :: <string> ,
    :required-init-keyword :text)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<text-changing-gadget-event>))
(define-domain initialize sealed <text-changing-gadget-event>)

(defmethod handle-event
    ((gadget <text-gadget>) (event <text-changing-gadget-event>)) (declare (dylan-results))
  (setf (gadget-text-buffer gadget) (event-text event))
  (execute-value-changing-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defun distribute-text-changing-callback
    ((gadget <text-gadget>) (text <string>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <text-changing-gadget-event>
                        :gadget gadget
                        :text text)))


(defclass <text-changed-gadget-event> (<text-changing-gadget-event>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<text-changed-gadget-event>))
(define-domain initialize sealed <text-changed-gadget-event>)

(defmethod handle-event
    ((gadget <text-gadget>) (event <text-changed-gadget-event>)) (declare (dylan-results))
  (setf (gadget-text-buffer gadget) (event-text event))
  (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defun distribute-text-changed-callback
    ((gadget <text-gadget>) (text <string>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <text-changed-gadget-event>
                        :gadget gadget
                        :text text)))
