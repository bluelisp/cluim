;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Intervals

; An interval is just some range within a buffer.  Note that the start BP
; is inclusive, but the end BP is _exclusive_.
(define-protocol <<interval>>
  getter (interval-start-bp
    interval :: <interval>) (=> bp :: (false-or <bp>))
  setter (interval-start-bp-setter
    bp :: (false-or <bp>) interval :: <interval>) (=> bp :: (false-or <bp>))
  getter (interval-end-bp
    interval :: <interval>) (=> bp :: (false-or <bp>))
  setter (interval-end-bp-setter
    bp :: (false-or <bp>) interval :: <interval>) (=> bp :: (false-or <bp>))
  getter (interval-buffer
    interval :: <interval>) (=> buffer :: <buffer>)
  function (copy-interval
    interval :: <interval> &key skip-test) (=> new-interval :: <interval>)
  getter (interval-read-only?
    interval :: <interval>) (=> read-only? :: <boolean>)
  setter (interval-read-only?-setter
    read-only? :: <boolean> interval :: <interval>) (=> read-only? :: <boolean>)
  ; Applies the function to all the lines in the buffer/node/section/interval
  function (do-lines
    function :: <function> interval :: (type-union <interval> <section>)
     &key from-end? skip-test) (=>)
  ; Applies the function to all the characters in the line/interval
  function (do-characters
    function :: <function> interval :: (type-union <line> <interval> <section>)
     &key :start _start :end _end from-end? skip-test) (=>)
  function (count-lines
    interval :: (type-union <string> <interval> <section>)
     &key skip-test cache-result?)
 (=> nlines :: <integer>)
  function (count-characters
    interval :: (type-union <string> <interval> <section>)
     &key skip-test cache-result?)
 (=> nchars :: <integer>))


; An interval ranges from its start BP to its end BP, inclusive
(defclass <basic-interval> (<interval>) ((dylan-slot
  sealed slot interval-start-bp :: <basic-bp> ,
    :required-init-keyword :start-bp) (dylan-slot
  sealed slot interval-end-bp :: <basic-bp> ,
    :required-init-keyword :end-bp)) (declare (dylan-modifiers open abstract)))

(defclass <simple-interval> (<basic-interval>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-interval>))
(define-domain initialize sealed <simple-interval>)

(defmethod make
    ((class (eql <interval>)) &rest initargs
     &key start-bp end-bp (in-order? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <simple-interval>)))
  (cond (in-order?
    (funcall ; If he said the BPs are already in order, believe him
    make <simple-interval>
         :start-bp (copy-bp start-bp) :end-bp (copy-bp end-bp)))
  (t
    (multiple-value-bind (sbp ebp) (order-bps start-bp end-bp))
    (make <simple-interval>
         :start-bp (copy-bp sbp) :end-bp (copy-bp ebp)))))

; Simple interface to create a <simple-interval>
(defun make-interval
    ((start-bp <basic-bp>) (end-bp <basic-bp>) &key (in-order? nil)) (declare (dylan-modifiers inline))
 (declare (dylan-results (interval <simple-interval>)))
  (assert (eq (bp-buffer start-bp) (bp-buffer end-bp))
         "The BPs %= and %= passed to 'make-interval' are from different buffers"
         start-bp end-bp)
  (make <interval> :start-bp start-bp :end-bp end-bp :in-order? in-order?))

(defmethod interval-buffer
    ((interval <basic-interval>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (buffer <basic-buffer>)))
  (bp-buffer (interval-start-bp interval)))

; Copies the interval and all of the lines in the interval
;--- This presently "flattens" the interval as it copies it, but we
;--- also need a version that preserves node and section structure when
;--- the interval exactly covers a (possibly nested) set of nodes
(defmethod copy-interval
    ((interval <basic-interval>)
     &key (skip-test structural-diagram-line?))
 (declare (dylan-results (new-interval <basic-interval>)))
  (let ((first-line nil)) (declare (dylan-type first-line (false-or <basic-line>))))
  (let ((last-line nil)) (declare (dylan-type last-line (false-or <basic-line>))))
  (local (local-method copy ((line <line>) (si <integer>) (ei <integer>) last?)
          (ignore last?)
          (let ((line (copy-line line :start si :end ei))) (declare (dylan-type line <basic-line>)))
          (unless first-line
            (setf first-line line))
          (setf (line-previous line) last-line)
          (when last-line
            (setf (line-next last-line) line))
          (setf last-line line)
          line))
  (do-lines copy interval :skip-test skip-test)
  (make-interval (line-start first-line) (line-end last-line) :in-order? t))


; Calls the function with four arguments: the line, the initial index
; and final index in the line, and a boolean value that is #t iff it's
; the last line in the interval
(defmethod do-lines
    ((function <function>) (interval <basic-interval>)
     &key (from-end? nil) (skip-test line-for-display-only?)) (declare (dylan-results))
  (let ((start-bp (interval-start-bp interval))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (interval-end-bp interval))) (declare (dylan-type end-bp <basic-bp>)))
  (multiple-value-bind (start-line start-index end-line end-index (step <function>)) (cond (from-end?
        (values (bp-line end-bp) (bp-index end-bp)
               (bp-line start-bp) (bp-index start-bp)
               line-previous-in-buffer))
      (t
        (values (bp-line start-bp) (bp-index start-bp)
               (bp-line end-bp) (bp-index end-bp)
               line-next-in-buffer))))
  (let ((buffer (bp-buffer start-bp))))
  (assert (eq buffer (bp-buffer end-bp))
         "The interval from %= to %= does not start and end in the same buffer"
         start-bp end-bp)
  (block break
    (loop for line = start-line
           then step (line , buffer , :skip-test nil) do
      (when (and line (or (not skip-test) (not (skip-test line))))
        (multiple-value-bind (si ei) (cond (from-end?
              (values (cond ((eq line end-line) end-index) (t 0))
                     (cond ((eq line start-line) start-index) (t (line-length line)))))
            (t
              (values (cond ((eq line start-line) start-index) (t 0))
                     (cond ((eq line end-line) end-index) (t (line-length line)))))))
        (function line si ei (eq line end-line)))
      (when (or (not line) (eq line end-line))
        (break)))))

(defmethod count-lines
    ((interval <basic-interval>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nlines <integer>)))
  (ignore cache-result?)
  (let ((n 0)) (declare (dylan-type n <integer>)))
  (do-lines (lambda ((line <line>) si ei last?)
             (ignore line si ei last?)
             (inc! n)) interval :skip-test skip-test)
  n)

(defmethod count-lines
    ((string <byte-string>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nlines <integer>)))
  (ignore skip-test cache-result?)
  (+ (count string #\Newline) 1))


(defmethod do-characters
    ((function <function>) (interval <interval>)
     &key :start _start :end _end (from-end? nil)
          (skip-test line-for-display-only?)) (declare (dylan-results))
  (ignore _start _end)
  (let ((start-line (bp-line (interval-start-bp interval)))))
  (let ((end-line (bp-line (interval-end-bp interval)))))
  (local (local-method do-chars ((line <line>) (si <integer>) (ei <integer>) last?) (declare (dylan-results))
          (ignore last?)
          (local (local-method maybe-do-newline () (declare (dylan-results))
                  ; Call function on '\n' if really in interval
                  (let ((length (line-length line))))
                  (when (dylan-select line
                          start-line (and (=> (<= si length)) (or (not (eq line end-line)) (< length ei)))
                          end-line (=> (< length ei))
                          otherwise => t)
                    (function #\Newline line length))))
          (when from-end? (maybe-do-newline))
          (do-characters function line
                        :start si :end ei :from-end? from-end?)
          (unless from-end? (maybe-do-newline))))
  (do-lines do-chars interval :from-end? from-end? :skip-test skip-test))

(defmethod count-characters
    ((interval <interval>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nchars <integer>)))
  (ignore cache-result?)
  (let ((last-index (bp-index (interval-end-bp interval)))))
  (let ((n 0)) (declare (dylan-type n <integer>)))
  (do-lines (lambda ((line <line>) (si <integer>) (ei <integer>) last?)
             (cond ((or (not last?) (> last-index (line-length line)))
               (funcall ; '+ 1' accounts for the newline character...
               inc! n (+ (- ei si) 1)))
             (t
               (inc! n (- ei si))))) interval :skip-test skip-test)
  n)

(defmethod count-characters
    ((string <byte-string>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nchars <integer>)))
  (ignore skip-test cache-result?)
  (size string))


; Note that this _does_ include a '\n' character at the end of each line
(defmethod as
    ((class (subclass <string>)) (interval <interval>))
 (declare (dylan-results (string <byte-string>)))
  (let ((string (make <byte-string> :size (count-characters interval)))))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (do-lines (lambda (line si ei last?)
             (let ((n (- ei si))) (declare (dylan-type n <integer>)))
             (funcall ; Use the fastest method available to copy the line contents
             copy-bytes string i (line-contents line) si n)
             (inc! i n)
             (cond ((or (not last?) (> ei (line-length line)))
               (setf (aref string i) #\Newline)
               (inc! i)))) interval :skip-test diagram-line?)
  string)


; If there are any read-only lines in the interval, just claim that
; the whole interval is read-only.  Subclasses of <interval> are, of
; course, free to change this rather blunt approximation
(defmethod interval-read-only?
    ((interval <basic-interval>)) (declare (dylan-results (read-only? <boolean>)))
  (let ((buffer (interval-buffer interval))))
  (or (buffer-read-only? buffer)
  (block return
      (local (local-method read-only? ((line <line>) si ei last?)
              (ignore si ei last?)
              (when (line-read-only? line)
                (return t))))
      (do-lines read-only? interval)
      nil)))

(defmethod interval-read-only?-setter
    ((read-only? <boolean>) (interval <basic-interval>)) (declare (dylan-results (read-only? <boolean>)))
  (local (local-method set-read-only ((line <line>) si ei last?)
          (ignore si ei last?)
          (setf (line-read-only? line) read-only?)))
  (do-lines set-read-only interval)
  read-only?)


(defmethod bp-within-interval?
    ((bp <basic-bp>) (interval <interval>)) (declare (dylan-results (within? <boolean>)))
  (block return
    (let ((start-bp (interval-start-bp interval))) (declare (dylan-type start-bp <basic-bp>)))
    (let ((end-bp (interval-end-bp interval))) (declare (dylan-type end-bp <basic-bp>)))
    (let ((_line (bp-line bp))))
    (let ((_index (bp-index bp))))
    (let ((first-line (bp-line start-bp))))
    (let ((last-line (bp-line end-bp))))
    (cond ((eq first-line last-line)
      ; Speed up the case of a single-line interval, since
      ; if crops up a lot during drag-selection
      (when (eq first-line _line)
        (let ((first-index (bp-index start-bp))))
        (let ((last-index (bp-index end-bp))))
        (and (<= first-index _index) (<= _index last-index))))
    (t
      (local (local-method within-interval? ((line <line>) si ei last?)
              (ignore last?)
              (when (eq _line line)
                (return (dylan-case
                         (eq line first-line) => (>= _index si)
                         (eq line last-line) => (<= _index ei)
                         otherwise => t)))))
      (do-lines within-interval? interval :skip-test nil)
      nil))))


;/ Nodes

(define-protocol <<node>> <<interval>>
  getter (node-next
    node :: <node>) (=> next :: (false-or <node>))
  setter (node-next-setter
    next :: (false-or <node>) node :: <node>) (=> next :: (false-or <node>))
  getter (node-previous
    node :: <node>) (=> previous :: (false-or <node>))
  setter (node-previous-setter
    previous :: (false-or <node>) node :: <node>) (=> previous :: (false-or <node>))
  getter (node-parent
    node :: <node>) (=> parent :: (false-or <node>))
  setter (node-parent-setter
    parent :: (false-or <node>) node :: <node>) (=> parent :: (false-or <node>))
  getter (node-children
    node :: <node>) (=> children :: <sequence>)
  setter (node-children-setter
    children :: <sequence> node :: <node>) (=> children :: <sequence>)
  getter (node-buffer
    node :: <node>) (=> buffer :: (false-or <buffer>))
  setter (node-buffer-setter
    buffer :: (false-or <buffer>) node :: <node>) (=> buffer :: (false-or <buffer>))
  getter (node-lock
    node :: <node>) (=> lock :: (false-or <exclusive-lock>))
  function (note-node-changed
    node :: <node>) (=>)
  ; For section nodes
  getter (node-section
    node :: <node>) (=> section :: (false-or <section>))
  setter (node-section-setter
    section :: <section> node :: <node>) (=> section :: <section>)
  getter (node-definition-signature
    node :: <node>) (=> signature)
  getter (node-definition-name
    node :: <node>) (=> name :: (false-or <string>))
  getter (node-definition-type
    node :: <node>) (=> type :: (false-or <symbol>)))

; Buffers are composed of a linked list of nodes.  Some of the nodes
; are likely to be <section-nodes> which contain <section> data.
(defclass <basic-node> (<basic-interval> <node>) ((dylan-slot
  sealed slot node-next :: false-or (<basic-node>) = nil ,
    :init-keyword :next) (dylan-slot
  sealed slot node-previous :: false-or (<basic-node>) = nil ,
    :init-keyword :previous) (dylan-slot
  ; Some buffers have their nodes in a tree structure
  ;--- Finish implementing the parent/children stuff (e.g., 'do-lines')
  sealed slot node-parent :: false-or (<basic-node>) = nil ,
    :init-keyword :parent) (dylan-slot
  sealed slot node-children :: <list> = #() ,
    :init-keyword :children) (dylan-slot
  sealed slot node-buffer :: false-or (<basic-buffer>) = nil ,
    :init-keyword :buffer) (dylan-slot
  sealed constant slot node-lock :: false-or (<exclusive-lock>) = nil ,
    :init-keyword :lock)) (declare (dylan-modifiers open abstract primary)))

(defmethod note-node-changed
    ((node <basic-node>)) (declare (dylan-results))
  (let ((buffer (node-buffer node))))
  (when buffer
    (note-buffer-changed buffer)))

(defmethod do-lines
    ((function <function>) (node <basic-node>)
     &key (from-end? nil) skip-test) (declare (dylan-results))
  (ignore from-end? skip-test)
  (error "There is no 'do-lines' method for the node %=" node))

(defmethod count-lines
    ((node <basic-node>) &key skip-test cache-result?)
 (declare (dylan-results (nlines <integer>)))
  (ignore skip-test cache-result?)
  (error "There is no 'count-lines' method for the node %=" node))


;/ Section nodes

; A section node is a node that contains a single section.  For example,
; file buffers consist of a sequence of section nodes, and each section
; node contains one section of the file.
(defclass <section-node> (<basic-node>) ((dylan-slot
  sealed slot node-section :: <basic-section> ,
    :required-init-keyword :section)) (declare (dylan-modifiers open abstract)))

(defmethod make
    ((class (eql <section-node>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (node <simple-section-node>)))
  (apply make <simple-section-node> initargs))

; Non-section nodes just return #f for this...
(defmethod node-section
    ((node <basic-node>)) (declare (dylan-results (section (singleton nil))))
  nil)


(defclass <simple-section-node> (<section-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-section-node>))
(define-domain initialize sealed <simple-section-node>)


(defmethod make-section-node
    ((buffer <buffer>) (section <section>)
     &key (node-class <section-node>))
 (declare (dylan-results (node <node>)))
  (let ((start-bp (make <bp>
           :line (section-start-line section) :index 0
           :buffer buffer))))
  (let ((end-bp (make <bp>
           :line (section-end-line section) :index (line-length (section-end-line section))
           :buffer buffer
           :moving? t))))
  ; Note that we don't associate the node with the buffer yet,
  ; since it will probably get added with 'add-node!' later
  (let ((node (make node-class
                  :start-bp start-bp :end-bp end-bp
                  :section section))))
  (push! (section-nodes section) node)
  node)

(defmethod make-empty-section-node
    ((buffer <buffer>)
     &key (section-class <section>)
          (node-class <section-node>))
 (declare (dylan-results (node <node>)))
  (let ((section (make-empty-section :section-class section-class))))
  (make-section-node buffer section :node-class node-class))


; A header node is a special node reserved for the header of a source
; file in some language.  Language-specific major modes are intended
; to provide a concrete class for this.
(defclass <header-node> (<section-node>) () (declare (dylan-modifiers open abstract)))

; Section nodes use the lock for the section itself
(defmethod node-lock
    ((node <section-node>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (lock (false-or <exclusive-lock>))))
  (section-lock (node-section node)))

(defmethod do-lines
    ((function <function>) (node <section-node>)
     &key (from-end? nil) (skip-test line-for-display-only?)) (declare (dylan-results))
  (do-lines function (node-section node) :from-end? from-end? :skip-test skip-test))

(defmethod count-lines
    ((node <section-node>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nlines <integer>)))
  (count-lines (node-section node)
              :skip-test skip-test :cache-result? cache-result?))


;/ Definition nodes

; A definition node is a special kind of section node that has some
; language-specific information associated with it.  Language-specific
; major modes are intended to provide a concrete class for this.
(defclass <definition-node> (<section-node>) () (declare (dylan-modifiers open abstract)))

(defmethod node-definition-signature
    ((node <node>)) (declare (dylan-results signature))
  nil)

; The default method asks the section what its signature is
(defmethod node-definition-signature
    ((node <definition-node>)) (declare (dylan-results signature))
  (section-definition-signature (node-section node)))


(defmethod node-definition-name
    ((node <node>)) (declare (dylan-results (name (false-or <string>))))
  nil)

; The default method asks the section what its name is
(defmethod node-definition-name
    ((node <definition-node>)) (declare (dylan-results (name (false-or <string>))))
  (section-definition-name (node-section node)))


(defmethod node-definition-type
    ((node <node>)) (declare (dylan-results (type (false-or <symbol>))))
  nil)

(defmethod node-definition-type
    ((node <definition-node>)) (declare (dylan-results (type (false-or <symbol>))))
  (section-definition-type (node-section node)))


(defmethod make
    ((class (eql <definition-node>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (node <simple-definition-node>)))
  (apply make <simple-definition-node> initargs))

(defclass <simple-definition-node> (<definition-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-definition-node>))
(define-domain initialize sealed <simple-definition-node>)
