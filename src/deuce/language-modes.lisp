;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Language-specific major modes, e.g., Dylan or C++

(defconstant <breakpoint-state> (one-of nil :|none|
             :|enabled-break| :|disabled-break| :|test-break| :|step|
             :|enabled-trace| :|disabled-trace| :|profile| :|current|
             :|warning| :|serious-warning|))

; Language-specific operations follow...
(define-protocol <<language-major-mode>> <<major-mode>>
  function (do-sectionize-buffer
    mode :: <major-mode> buffer :: <buffer>) (=> sectionized? :: <boolean>)
  function (do-sectionize-container
    mode :: <major-mode> container :: <source-container>) (=> sectionized? :: <boolean>)
  function (do-resectionize-section
    mode :: <major-mode> section :: <section>) (=> resectionized? :: <boolean>)
  function (do-note-line-changed
    mode :: <major-mode> line :: <line>) (=> line :: <line>)
  ; Returns an interval containing the entire definition around the BP,
  ; which is often simply the node containing the current section
  function (do-definition-interval
    mode :: <major-mode> bp :: <bp>) (=> interval :: (false-or <interval>))
  ; Returns an interval containing a "relevant" definition name near the BP
  function (do-relevant-function-interval
    mode :: <major-mode> bp :: <bp>) (=> interval :: (false-or <interval>))
  ; Motion
  function (do-move-over-expressions
    mode :: <major-mode> bp :: <bp> n :: <integer> &key fixup? interval)
 (=> bp :: (false-or <bp>))
  function (do-move-up-or-down-expressions
    mode :: <major-mode> bp :: <bp> n :: <integer> &key fixup? interval)
 (=> bp :: (false-or <bp>))
  function (do-insert-comment
    mode :: <major-mode> line :: <line> &key column)
 (=> bp :: (false-or <bp>))
  ; Indentation
  ; 'nchars' is the change in the number of characters of indentation
  ; 'dx' is the change of the indentation width, measured in characters
  function (do-indent-line
    mode :: <major-mode> line :: <line>)
 (=> bp :: (false-or <bp>) nchars :: <integer> dx :: <integer>)
  function (do-indent-region
    mode :: <major-mode> region :: <interval>) (=>)
  function (do-comment-region
    mode :: <major-mode> region :: <interval> &key comment?) (=>)
  ; Environment query
  ; The interval argument contains the "object" to query about
  function (do-edit-definition
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-complete-name
    mode :: <major-mode> interval :: <interval> window :: <window>
     &key menu?)
 (=> completion :: (type-union <string> <boolean>) ambiguous? :: <boolean>)
  function (do-complete-dynamically
    mode :: <major-mode> interval :: <interval> window :: <window>
     &key menu? completion-state)
 (=> completion :: (type-union <string> <boolean>) ambiguous? :: <boolean>)
  function (do-describe-object
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-browse-object
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-browse-class
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-browse-function
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-show-arglist
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (do-show-documentation
    mode :: <major-mode> interval :: <interval> window :: <window> &key name)
 (=> success? :: <boolean>)
  function (definition-browser-parameters
    mode :: <major-mode> interval :: <interval> what)
 (=> definition name-key :: <function> generator :: <function>
     major-mode :: <major-mode> node-class :: (subclass <definition-node>))
  ; Compilation
  function (compilation-supported?
    mode :: <major-mode>) (=> compilation-supported? :: <boolean>)
  function (do-compile-to-core
    mode :: <major-mode> interval :: <interval>) (=>)
  function (do-compile-file
    mode :: <major-mode> pathname :: <pathname>) (=>)
  function (do-load-file
    mode :: <major-mode> pathname :: <pathname>) (=>)
  function (do-build-project
    mode :: <major-mode> buffer :: <buffer> scope) (=>)
  function (do-macroexpand
    mode :: <major-mode> interval :: <interval> stream :: <stream>) (=>)
  ; Breakpoints -- 'state' is #f, #"none", #"enabled-break", #"disabled-break", etc
  function (line-breakpoint?
    mode :: <major-mode> line :: <line>) (=> state :: <breakpoint-state>)
  function (line-breakpoint?-setter
    state :: <breakpoint-state> mode :: <major-mode> line :: <line>)
 (=> state :: <breakpoint-state>)
  function (line-breakpoint-icon
    mode :: <major-mode> line :: <line> window :: <window>)
 (=> image :: (false-or <object>)))

(defclass <language-mode> (<major-mode>) () (declare (dylan-modifiers open abstract)))


;/ Purely syntactic language-mode operations

; The default method doesn't need to do anything, because the act of
; creating a buffer already ensures a single node with a section in it
(defmethod do-sectionize-buffer
    ((mode <major-mode>) (buffer <buffer>)) (declare (dylan-results (sectionized? <boolean>)))
  nil)

; Default method does nothing
(defmethod do-sectionize-container
    ((mode <major-mode>) (container <source-container>)) (declare (dylan-results (sectionized? <boolean>)))
  nil)

; Default method does nothing
(defmethod do-resectionize-section
    ((mode <major-mode>) (section <section>)) (declare (dylan-results (resectionized? <boolean>)))
  nil)

; Default method does nothing
(defmethod do-note-line-changed
    ((mode <major-mode>) (line <basic-line>)) (declare (dylan-results (line <basic-line>)))
  line)


(defmethod do-definition-interval
    ((mode <major-mode>) (bp <basic-bp>))
 (declare (dylan-results (interval (false-or <basic-interval>))))
  ;--- This presumes that the sectionization is up to date...
  (let ((node (bp-node bp))))
  (and node (make-interval (interval-start-bp node) (interval-end-bp node) :in-order? t)))

(defmethod do-relevant-function-interval
    ((mode <major-mode>) (bp <basic-bp>))
 (declare (dylan-results (interval (false-or <basic-interval>))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  ; Use the atom right under the point
  (let ((sbp (cond ((eq (atom-syntax (bp-character-before bp)) $atom-delimiter)
              (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
            (t
              (move-over-atoms bp -1 :interval node))))))
  (let ((ebp (move-over-atoms sbp 1 :interval node))))
  (make-interval sbp ebp :in-order? t))


(defmethod do-move-over-expressions
    ((mode <major-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp)))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (move-over-lists bp n :fixup? fixup? :interval interval))

(defmethod do-move-up-or-down-expressions
    ((mode <major-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp)))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (move-up-or-down-lists bp n :fixup? fixup? :interval interval))


; This should be run inside a 'with-change-recording' of a paste change record
(defmethod do-insert-comment
    ((mode <major-mode>) (line <basic-line>) &key column)
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (ignore column)
  nil)


(defmethod do-indent-line
    ((mode <major-mode>) (line <basic-line>))
 (declare (dylan-results (bp (false-or <basic-bp>)) (nchars <integer>) (dx <integer>)))
  (values nil 0 0))

(defmethod do-indent-region
    ((mode <major-mode>) (region <basic-interval>)) (declare (dylan-results))
  (local (local-method indent ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (do-indent-line mode line)))
  (do-lines indent region))

; This should be run inside a 'with-change-recording' of a replace change record
(defmethod do-comment-region
    ((mode <major-mode>) (region <basic-interval>) &key comment?) (declare (dylan-results))
  (ignore comment?)
  nil)


;/ Stubs for operations that require querying an environment

(defmethod do-edit-definition
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)


(defmethod do-complete-name
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key (menu? nil))
 (declare (dylan-results (completion (type-union <string> <boolean>)) (ambiguous? <boolean>)))
  (values nil nil))

(defmethod do-complete-dynamically
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key (menu? nil) :completion-state (state nil))
 (declare (dylan-results (completion (type-union <string> <boolean>)) (ambiguous? <boolean>)))
  (multiple-value-bind (word word-bp search-bp reverse? completion) (cond ((aref state 0)
        (values (aref state 0) (aref state 1) (aref state 2) (aref state 3) (aref state 4)))
      (t
        (multiple-value-bind (bp1 bp2) (atom-under-bp (point)))
        (let ((word (and (eq (atom-syntax (bp-character bp1)) $atom-alphabetic)
                    (as <byte-string> (make-interval bp1 bp2 :in-order? t))))))
        (values word bp1 bp1 t word))))
  (setf (aref state 0) nil)                ; assume failure
  (when word
    (let ((bp search-bp)))
    (block break
      (local (local-method maybe-break ()
              (when bp
                (let ((is-atom? (not (eq (atom-syntax (bp-character-before bp)) $atom-alphabetic)))))
                (multiple-value-bind (bp1 bp2) (atom-under-bp bp))
                (setf bp (cond (reverse? bp1) (t bp2)))
                (when is-atom?
                  (let ((string (as <byte-string> (make-interval bp1 bp2 :in-order? t)))))
                  (when (and (not (string-equal? string completion)) (not (string-equal? string word)))
                    (setf completion string)
                    (break))))))
      ; 'reverse?' could be either #t or #f here
      (loop while bp do
        (setf bp (search bp word :reverse? reverse?))
        (maybe-break))
      ; Switch to searching forward when reverse search fails
      (when (and (not bp) reverse?)
        (setf bp (move-over-atoms word-bp 1))
        (setf reverse? nil)
        (loop while bp do
          (setf bp (search bp word :reverse? reverse?))
          (maybe-break))))
    (when (and bp completion)
      (setf (aref state 0) word)
      (setf (aref state 1) word-bp)
      (setf (aref state 2) bp)
      (setf (aref state 3) reverse?)
      (setf (aref state 4) completion)
      (values completion nil))))

(defun reset-dynamic-completion-state
    ((frame <editor-state-mixin>)) (declare (dylan-results (state <simple-object-vector>)))
  (let ((state (or (frame-dynamic-completion-state frame)
      (setf (frame-dynamic-completion-state frame) (vector nil nil nil nil nil))))) (declare (dylan-type state <simple-object-vector>)))
  (unless (eq (frame-last-command-type frame) :|dynamic-complete|)
    (setf (aref state 0) nil))
  state)


(defmethod do-describe-object
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)

(defmethod do-browse-object
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)

(defmethod do-browse-class
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)

(defmethod do-browse-function
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)


(defmethod do-show-arglist
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)

(defmethod do-show-documentation
    ((mode <major-mode>) (interval <basic-interval>) (window <basic-window>)
     &key name)
 (declare (dylan-results (success? <boolean>)))
  (ignore name)
  nil)


(defmethod definition-browser-parameters
    ((mode <major-mode>) (interval <basic-interval>) what)
 (declare (dylan-results definition (name-key <function>) (generator <function>)
     (major-mode <major-mode>) (node-class (subclass <definition-node>))))
  (values nil (always "") (always (vector)) mode <definition-node>))


(defmethod compilation-supported?
    ((mode <major-mode>)) (declare (dylan-results (compilation-supported? <boolean>)))
  nil)

(defmethod do-compile-to-core
    ((mode <major-mode>) (interval <basic-interval>)) (declare (dylan-results))
  nil)

(defmethod do-compile-file
    ((mode <major-mode>) (pathname <pathname>)) (declare (dylan-results))
  nil)

(defmethod do-load-file
    ((mode <major-mode>) (pathname <pathname>)) (declare (dylan-results))
  nil)

(defmethod do-build-project
    ((mode <major-mode>) (buffer <basic-buffer>) (scope <symbol>)) (declare (dylan-results))
  nil)

(defmethod do-macroexpand
    ((mode <major-mode>) (interval <basic-interval>) (stream <stream>)) (declare (dylan-results))
  nil)


;/ Breakpoints

(defmethod line-breakpoint?
    ((mode <major-mode>) (line <basic-line>))
 (declare (dylan-results (state <breakpoint-state>)))
  nil)

(defmethod line-breakpoint?-setter
    ((state <breakpoint-state>) (mode <major-mode>) (line <basic-line>))
 (declare (dylan-results (state <breakpoint-state>)))
  state)

(defmethod line-breakpoint-icon
    ((mode <major-mode>) (line <basic-line>) (window <basic-window>))
 (declare (dylan-results (image (false-or <object>))))
  (ignore window)
  (let ((state (line-breakpoint? mode line))))
  (and state (dylan-select state
            :|none| => $potential-breakpoint
            :|enabled-break| => $enabled-breakpoint
            :|disabled-break| => $disabled-breakpoint
            :|step| => $step-breakpoint
            :|test-break| => $test-breakpoint
            :|enabled-trace| => $enabled-tracepoint
            :|disabled-trace| => $disabled-tracepoint
            :|profile| => $profile-point
            :|current| => $current-location
            :|warning| => $warning
            :|serious-warning| => $serious-warning)))


;/ Line display with breakpoint icons

;--- Need a more modular way to do this
(defconstant $breakpoint-image-width 20 (declare (dylan-type $breakpoint-image-width <integer>)))
(defconstant $breakpoint-image-height 16 (declare (dylan-type $breakpoint-image-height <integer>)))
(defconstant $breakpoint-image-offset 2 (declare (dylan-type $breakpoint-image-offset <integer>)))

(defmethod display-line
    ((line <text-line>) (mode <language-mode>) (window <basic-window>)
     (x <integer>) (y <integer>)
     &key :start (_start 0) :end (_end (line-length line)) (align-y :|top|)) (declare (dylan-results))
  (let ((image (line-breakpoint-icon mode line window))))
  (when (and image (equal _start 0))        ; no icon on continuation lines
    (let ((image-y (cond ((eq align-y :|top|) y) (t (+ (- y $breakpoint-image-height) 2))))))
    (draw-image window (standard-images window image) x (+ image-y $breakpoint-image-offset)))
  (next-method line mode window (+ x $breakpoint-image-width) y
              :start _start :end _end :align-y align-y))

(defmethod line-size
    ((line <text-line>) (mode <language-mode>) (window <basic-window>)
     &key :start _start :end _end)
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (ignore _start _end)
  (multiple-value-bind (width height baseline) (next-method))
  (funcall ; The width of a breakpoint line has to include the icons on the left...
  values (+ width $breakpoint-image-width) height baseline))

(defmethod position->index
    ((line <text-line>) (mode <language-mode>) (window <basic-window>)
     (x <integer>))
 (declare (dylan-results (index <integer>)))
  (let ((x (- x $breakpoint-image-width))))
  (cond ((< x 0) 0) (t (next-method line mode window x))))

(defmethod index->position
    ((line <text-line>) (mode <language-mode>) (window <basic-window>)
     (index <integer>))
 (declare (dylan-results (x <integer>)))
  (next-method line mode window index))

(defmethod line-margin
    ((line <text-line>) (mode <language-mode>) (window <basic-window>))
 (declare (dylan-results (margin <integer>)))
  $breakpoint-image-width)
