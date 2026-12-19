;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Lines

(define-protocol <<line>>
  getter (line-next
    line :: <line>) (=> next :: (false-or <line>))
  setter (line-next-setter
    next :: (false-or <line>) line :: <line>) (=> next :: (false-or <line>))
  getter (line-previous
    line :: <line>) (=> previous :: (false-or <line>))
  setter (line-previous-setter
    previous :: (false-or <line>) line :: <line>) (=> previous :: (false-or <line>))
  getter (line-section
    line :: <line>) (=> section :: (false-or <section>))
  setter (line-section-setter
    section :: (false-or <section>) line :: <line>) (=> section :: (false-or <section>))
  getter (line-modification-tick
    line :: <line>) (=> tick :: <integer>)
  setter (line-modification-tick-setter
    tick :: <integer> line :: <line>) (=> tick :: <integer>)
  getter (line-bps
    line :: <line>) (=> bps :: <sequence>)
  setter (line-bps-setter
    bps :: <sequence> line :: <line>) (=> bps :: <sequence>)
  getter (line-properties
    line :: <line>) (=> properties :: <sequence>)
  setter (line-properties-setter
    properties :: <sequence> line :: <line>) (=> properties :: <sequence>)
  getter (line-contents-properties
    line :: <line>) (=> properties :: <sequence>)
  setter (line-contents-properties-setter
    properties :: <sequence> line :: <line>) (=> properties :: <sequence>)
  function (line-empty?
    line :: <line> &key index) (=> empty? :: <boolean>)
  function (copy-line
    line :: <line> &key :start _start :end _end) (=> new-line :: <line>)
  function (note-line-changed
    line :: <line>) (=> line :: <line>)
  getter (line-read-only?
    line :: <line>) (=> read-only? :: <boolean>)
  setter (line-read-only?-setter
    read-only? :: <boolean> line :: <line>) (=> read-only? :: <boolean>)
  getter (line-for-display-only?
    line :: <line>) (=> display-only? :: <boolean>)
  ; Text lines
  getter (line-length
    line :: <line>) (=> length :: <integer>)
  setter (line-length-setter
    length :: <integer> line :: <line>) (=> length :: <integer>)
  getter (line-contents
    line :: <line>) (=> contents :: <string>)
  setter (line-contents-setter
    contents :: <string> line :: <line>) (=> contents :: <string>)
  getter (line-style-changes
    line :: <line>) (=> changes :: <vector>)
  setter (line-style-changes-setter
    changes :: <vector> line :: <line>) (=> changes :: <vector>)
  ; Saving lines to files
  function (dump-line
    line :: <line> stream :: <stream>) (=>)
  ; Conserving memory
  function (gc-line
    line :: <line>) (=>))

; Lines are the primary storage unit for data, and are maintained as
; a doubly-linked list.  Lines are held in sections.  Note that lines
; can be what you normally think of as textual lines, but we also
; support the notion of a diagram line that contains graphical data.
(defclass <basic-line> (<line>) ((dylan-slot
  sealed slot line-next :: false-or (<basic-line>) = nil ,
    :init-keyword :next) (dylan-slot
  sealed slot line-previous :: false-or (<basic-line>) = nil ,
    :init-keyword :previous) (dylan-slot
  sealed slot line-section :: false-or (<basic-section>) = nil ,
    :init-keyword :section) (dylan-slot
  ; The line modification tick is used to help drive redisplay
  sealed slot line-modification-tick :: <integer> = *tick*) (dylan-slot
  ; A set of any moving BPs that point to this line
  sealed slot line-bps :: <list> = #()) (dylan-slot
  ; The (relatively) permanent properties of the line
  sealed slot line-properties :: <list> = #() ,
    :init-keyword :properties) (dylan-slot
  ; The properties of the line based on its contents
  sealed slot line-contents-properties :: <list> = #())) (declare (dylan-modifiers open abstract primary)))

;--- Zwei has "copy on write" lines in 'mung-line' -- do we need this?
(defmethod note-line-changed
    ((line <basic-line>)) (declare (dylan-results (line <basic-line>)))
  (setf (funcall ; Bump the modification tick and flush contents properties
  line-modification-tick line) (tick))
  (setf (line-contents-properties line) (list))
  ; Let the major mode know the line changed
  (let ((node (line-node line))))
  (let ((buffer (and node (node-buffer node)))))
  (when buffer
    (setf line (do-note-line-changed (buffer-major-mode buffer) line)))
  ; Notify the section that one of its lines changed
  (let ((section (line-section line))))
  (when section
    (note-section-changed section))
  line)


(defmethod line-read-only?
    ((line <basic-line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (read-only? <boolean>)))
  (eq (funcall ; We overload the modification tick to indicate a read-only line
  ; This has the advantage that 'display-line-tick' of a display line
  ; will always be greater than the tick of a read-only line
  line-modification-tick line) -1))

(defmethod line-read-only?-setter
    ((read-only? <boolean>) (line <basic-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (read-only? <boolean>)))
  (setf (line-modification-tick line) (cond (read-only? -1) (t *tick*)))
  read-only?)


(defmethod line-for-display-only?
    ((line <basic-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (display-only? <boolean>)))
  nil)


;/ Text lines

; A line containing text
(defclass <text-line> (<basic-line>) ((dylan-slot
  ; We keep the length separately from since strings aren't stretchy.
  ; That is, we allocate more contents than we need, and use 'line-length'
  ; to indicate the active part of the string.
  sealed slot line-length :: <integer> ,
    :setter %length-setter ,
    :required-init-keyword :length) (dylan-slot
  sealed slot line-contents :: <byte-string> ,
    :setter %contents-setter ,
    :required-init-keyword :contents)) (declare (dylan-modifiers open abstract)))

(defmethod text-line?
    ((line <line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (text-line? <boolean>)))
  nil)

(defmethod text-line?
    ((line <text-line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (text-line? <boolean>)))
  t)


; For deciding how much to "pre-emptively" grow line contents
(defconstant $line-expansion-factor 1.2 (declare (dylan-type $line-expansion-factor <single-float>)))

; For deciding when to shrink lines during "garbage collection"
;--- Make this be the platform's smallest memory allocation unit?
(defconstant $line-gc-size-margin 8 (declare (dylan-type $line-gc-size-margin <integer>)))


(defmethod line-length-setter
    ((length <integer>) (line <text-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (length <integer>)))
  (let ((contents (line-contents line))))
  (let ((contents-length (size contents))))
  (when (> length contents-length)
    ; Ensure there's enough room in the contents for the new length
    (let ((new-contents (make (object-class contents)
             :size (max length
                       (floor (* contents-length $line-expansion-factor)))))))
    (copy-bytes new-contents 0 contents 0 (line-length line))
    (setf (%contents line) new-contents))
  (setf (%length line) length)
  (note-line-changed line)        ; note the change!
  length)

(defmethod line-contents-setter
    ((contents <byte-string>) (line <text-line>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (contents <byte-string>)))
  (setf (%length line) (size contents))
  (setf (%contents line) contents)
  (note-line-changed line)        ; note the change!
  contents)

; This copies neither the line's section nor its properties.  That can be
; done at a higher level if necessary.
(defmethod copy-line
    ((line <text-line>)
     &key :start (_start <integer> 0) :end (_end <integer> (line-length line))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-line <text-line>)))
  (make (object-class line)
       :next nil :previous nil :section nil
       :length (- _end _start)
       :contents (copy-sequence (line-contents line) :start _start :end _end)))

; Text lines are considered empty if they contain only whitespace
(defmethod line-empty?
    ((line <text-line>) &key (index <integer> 0)) (declare (dylan-modifiers sealed)) (declare (dylan-results (empty? <boolean>)))
  (or (equal (line-length line) 0)
  (not (position-if (line-contents line)
                 (lambda ((ch <byte-character>)) (not (any-whitespace-char? ch)))
                 ; Whitespace tends to be at the beginning of a line, so
                 ; searching backwards for non-whitespace is likely faster
                 :start index :end (line-length line) :from-end? t))))

(defmethod gc-line
    ((line <text-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((length (line-length line))))
  (let ((contents (line-contents line))))
  (when (> (size contents) (+ length $line-gc-size-margin))
    (setf (line-contents line) (copy-sequence contents :end length))))

(defmethod make
    ((class (eql <text-line>)) &rest initargs &key contents length &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (line <fixed-text-line>)))
  (apply make <fixed-text-line>
        :contents contents
        :length (or length (size contents))
        initargs))


; A line containing only fixed-width text of the default style
(defclass <fixed-text-line> (<text-line>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<fixed-text-line>))
(define-domain initialize sealed <fixed-text-line>)

(defmethod line-style-changes
    ((line <fixed-text-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (changes <vector>)))
  (vector))

(defmethod line-style-changes-setter
    ((changes <vector>) (line <fixed-text-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (changes <vector>)))
  (error "You can't set the style attributes of a fixed text line this way"))

(defmethod dump-line
    ((line <fixed-text-line>) (stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (write-line stream (line-contents line) :start 0 :end (line-length line)))


; A line containing arbitrary ("rich") text and images
(defclass <rich-text-line> (<text-line>) ((dylan-slot
  sealed slot line-style-changes :: <vector> = #[] ,
    :init-keyword :style-changes)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<rich-text-line>))
(define-domain initialize sealed <rich-text-line>)

; Lines start out with the window's default font and color $default-foreground,
; and all shifts happen explicitly (which is why there's no end index)
(defclass <style-change> (<object>) ((dylan-slot
  ; The index at which the font/color shift happens
  sealed slot style-change-index :: <integer> ,
    :required-init-keyword :index) (dylan-slot
  ; The font, given as a <font>
  ; Images are represented having this be an image instead of a font
  sealed slot style-change-font = nil ,                ; use 'window-default-font'
    :init-keyword :font) (dylan-slot
  ; The color, given as a <color> or foreground/background
  sealed slot style-change-color = $default-foreground ,
    :init-keyword :color)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<style-change>))
(define-domain initialize sealed <style-change>)

(defmethod copy-line
    ((line <rich-text-line>)
     &key :start (_start <integer> 0) :end (_end <integer> (line-length line))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-line <rich-text-line>)))
  (let ((new-line (next-method))))
  (setf (line-style-changes new-line) (copy-sequence (line-style-changes line)))
  new-line)

(defmethod dump-line
    ((line <rich-text-line>) (stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;---*** Dump 'line-style-changes' as well as the text
)


; Calls the function with three arguments: the character, the line, and the
; index of the character within the line
(defmethod do-characters
    ((function <function>) (line <text-line>)
     &key :start (_start <integer> 0) :end (_end <integer> (line-length line))
          (from-end? nil) skip-test) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore skip-test)
  (let ((contents (line-contents line))) (declare (dylan-type contents <byte-string>)))
  (range-check contents (line-length line) _start _end)
  (multiple-value-bind ((_start <integer>) (_end <integer>) (_step <integer>)) (cond (from-end? (values (- _end 1) (- _start 1) -1))
      (t (values _start _end 1))))
  (without-bounds-checks
    (loop for i :: <integer> = _start then i + _step ,
         :until i = _end do
      (let ((char (aref contents i))))
      (function char line i))))

; Note that this does not include a trailing '\n' character!
(defmethod as
    ((class (subclass <string>)) (line <text-line>))
 (declare (dylan-results (string <byte-string>)))
  (let ((length (line-length line))))
  (let ((contents (line-contents line))))
  (let ((string (make <byte-string> :size length))))
  (funcall ; Use the fastest method available to copy the line contents
  copy-bytes string 0 contents 0 length)
  string)


;/ Diagram lines

; A line containing arbitrary text and/or diagrams.  Note that Deuce
; doesn't support editing of diagram lines, just their display.
(defclass <diagram-line> (<basic-line>) () (declare (dylan-modifiers open abstract)))

(defmethod diagram-line?
    ((line <line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (diagram? <boolean>)))
  nil)

(defmethod diagram-line?
    ((line <diagram-line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (diagram? <boolean>)))
  t)

; The text length of a diagram line is zero
(defmethod line-length
    ((line <diagram-line>)) (declare (dylan-results (length <integer>)))
  0)

; The text contents of a diagram line is the null string
(defmethod line-contents
    ((line <diagram-line>)) (declare (dylan-results (contents <byte-string>)))
  "")

(defmethod line-contents-setter
    ((contents <byte-string>) (line <diagram-line>))
 (declare (dylan-results (contents <byte-string>)))
  (error "There is no 'line-contents-setter' method for the diagram line %=" line))

(defmethod as
    ((class (subclass <string>)) (line <diagram-line>))
 (declare (dylan-results (string <byte-string>)))
  (line-contents line))

; Diagram lines usually act as though they're empty
(defmethod line-empty?
    ((line <diagram-line>) &key index) (declare (dylan-results (empty? <boolean>)))
  (ignore index)
  t)


(defmethod do-characters
    ((function <function>) (line <diagram-line>)
     &key :start _start :end _end from-end? skip-test) (declare (dylan-results))
  (ignore _start _end from-end? skip-test)
  (error "There is no 'do-characters' method for the diagram line %=" line))

(defmethod dump-line
    ((line <diagram-line>) (stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (error "There is no 'dump-line' method for the diagram line %=" line))

(defmethod gc-line
    ((line <diagram-line>)) (declare (dylan-results))
  ; Nothing to GC for the basic <diagram-line> class
  nil)


; A diagram line used for display only.
; Note that client-level navigation functions (such as 'line-next-in-buffer')
; generally skip over structural diagram lines.
(defclass <structural-diagram-line> (<diagram-line>) () (declare (dylan-modifiers open abstract)))

(defmethod structural-diagram-line?
    ((line <line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (sdl? <boolean>)))
  nil)

(defmethod structural-diagram-line?
    ((line <structural-diagram-line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (sdl? <boolean>)))
  t)

(defmethod do-characters
    ((function <function>) (line <structural-diagram-line>)
     &key :start _start :end _end from-end? skip-test) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore _start _end from-end? skip-test)
  nil)

; By default, structural diagram lines don't get saved.
(defmethod dump-line
    ((line <structural-diagram-line>) (stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod line-for-display-only?
    ((line <structural-diagram-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (display-only? <boolean>)))
  t)
