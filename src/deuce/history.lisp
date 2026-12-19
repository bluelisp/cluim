;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Basic history support

(defparameter $default-history-length 40 (declare (dylan-type $default-history-length <integer>)))

(defconstant <yank-state> (one-of :|clipboard| :|yank| :|yank-next|))

(defclass <basic-history> (<object>) ((dylan-slot
  sealed constant slot %lock :: <recursive-lock> = make (<recursive-lock>)) (dylan-slot
  sealed slot %elements :: <list> = #()) (dylan-slot
  sealed slot %current-length :: <integer> = 0) (dylan-slot
  sealed slot %maximum-length :: false-or (<integer>) = $default-history-length ,
    :init-keyword :maximum-length) (dylan-slot
  sealed slot %rotation :: <integer> = 0) (dylan-slot        ; state for 'yank-next'
  sealed slot %position :: <integer> = 0) (dylan-slot        ; 'yank' to 'yank-next' communication
  sealed slot %temporary-element = nil) (dylan-slot                ; can be bound to temporary front of list
  ; Where should 'yank-next' get the next element from?
  sealed slot %yank-state :: <yank-state> = :|yank| ,
    :init-keyword :yank-state)) (declare (dylan-modifiers open abstract primary)))

(defmethod initialize-yank-state
    ((history <basic-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%yank-state history) :|yank|))

; Number of elements in the history, including the temporary element
(defmethod history-length
    ((history <basic-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (length <integer>)))
  (cond ((%temporary-element history)
    (+ (%current-length history) 1))
  (t
    (%current-length history))))

; Get the element from HISTORY indexed by INDEX
(defmethod history-element
    ((history <basic-history>) (index <integer>) &key fixup?) (declare (dylan-modifiers sealed))
 (declare (dylan-results elt (index (false-or <integer>))))
  (block return
    (let ((delta 0)) (declare (dylan-type delta <integer>)))
    (with-lock (%lock history)
      (when (%temporary-element history)
        (when (or (equal index 0) (and fixup? (< index 0)))
          (return (%temporary-element history) 0))
        (inc! index)
        (dec! delta))
      (let ((elements (%elements history))))
      (dylan-case
        (< index 0) =>
          (values (and (and fixup? (not (empty? elements))) (head elements)) delta)
        (< index (%current-length history)) =>
          (values (and (not (empty? elements)) (aref elements index)) (+ index delta))
        fixup? =>
          (values (and (not (empty? elements)) (last elements)) (- (+ (%current-length history) delta) 1))
        otherwise =>
          (values nil nil)))))

; Walk over the elements in the history, starting at INDEX offset by OFFSET,
; continuing CUTOFF-LENGTH times.  FUNCTION gets called with two arguments,
; the element and its index.  If TEST is supplied, it should be a function
; of one argument, the element.
(defmethod do-history-elements
    ((function <function>) (history <basic-history>)
     &key index (offset <integer> 0) cutoff-length test) (declare (dylan-modifiers sealed))
  (let ((index (dylan-case
        (not index) => offset
        (> index 0) => (- (+ offset index) 1)
        otherwise => (+ offset index)))) (declare (dylan-type index <integer>)))
  (let ((length (history-length history))))
  (let ((n (cond (cutoff-length (min length cutoff-length)) (t length)))) (declare (dylan-type n <integer>)))
  (loop for i :: <integer> from 0 below n do
    (unless (and (< -1 index) (< index length))
      (setf index (modulo index length)))
    (let ((elt (history-element history index))))
    (when (and (history-element-visible? history elt)
          (or (not test) (test elt)))
      (function elt index))
    (inc! index)))

; This is the guts of c-Y/c-m-Y, or c-sh-Y/c-m-sh-Y.
; Returns an element, or #f if it can't find one (that matches).
; INDEX is the index at which to start looking for a matching element.
; If TEST is supplied, it should be a function of one argument, an element.
(defmethod yank-from-history
    ((history <basic-history>) &key index test) (declare (dylan-results elt))
  (block return
    (let ((idx (dylan-case
          (not index) => (%rotation history)
          (> index 0) => (- index 1)
          (< index 0) => index
          otherwise => (error "Zero should have been handled at a higher level")))) (declare (dylan-type idx <integer>)))
    (let ((fixup? t)))
    (with-lock (%lock history)
      (setf (%yank-state history) :|yank-next|)
      (loop while t do
        (multiple-value-bind (elt position) (history-element history idx :fixup? fixup?))
        (dylan-case
          (not elt) =>
            (return nil)
          (and (or index (history-element-visible? history elt)) (or (not test) (test elt))) =>
            (setf (%position history) position)
            (return elt))
        (inc! idx)
        (setf fixup? nil)))))

; This is the guts of m-Y or m-sh-Y (having already figured out that the last
; command was a yanking command and which history it used).
; Returns #f if it fails to find anything different.
; INDEX and TEST are as for 'yank-from-history'.
(defmethod yank-next-from-history
    ((history <basic-history>) &key (index <integer> 1) test) (declare (dylan-results elt))
  (block return
    (when (equal index 0)
      (error "Zero should have been handled at a higher level"))
    (when (%position history)
      (with-lock (%lock history)
        (setf (%yank-state history) :|yank-next|)
        (let ((old-elt (history-element history (%position history)))))
        (local (local-method do-element (elt (idx <integer>))
                (unless (history-elements-equal? history elt old-elt)
                  (setf (%rotation history) idx)
                  (setf (%position history) idx)
                  (return elt))))
        (do-history-elements do-element history
                            :index (+ (%position history) 1) :offset index :test test)))))

; Push an element onto the front of the history and extend its length
(defmethod history-push
    ((history <basic-history>) elt) (declare (dylan-results))
  (with-lock (%lock history)
    (let ((top-elt (history-top history))))
    ; It saves space and is a nicer user interface if we don't push the new
    ; element if it is equal to the element currently on top
    (unless (and top-elt (history-elements-equal? history elt top-elt))
      (cond ((equal (%current-length history) (%maximum-length history))
        (let ((last-pair (progn
                          (let ((last-pair (%elements history))))
                          (loop for i :: <integer> from 0 below history . %current-length - 3 do
                            (setf last-pair (tail last-pair)))
                          last-pair))))
        (push! (%elements history) elt)
        (setf (tail last-pair) (list (head (tail last-pair)))))
      (t
        (push! (%elements history) elt)
        (inc! (%current-length history)))))
    (setf (%rotation history) 0)
    (setf (%temporary-element history) nil)))

; Pop the top element from the history, and reduce its length.
(defmethod history-pop
    ((history <basic-history>)) (declare (dylan-results elt))
  (with-lock (%lock history)
    (when (> (%current-length history) 0)
      (dec! (%current-length history))
      (let ((elt (head (%elements history)))))
      (setf (%elements history) (tail (%elements history)))
      elt)))

(defmethod history-top
    ((history <basic-history>)) (declare (dylan-results elt))
  (and (not (empty? (%elements history))) (head (%elements history))))

; Replace the top element of the history with a new element.
(defmethod history-top-setter
    (elt (history <basic-history>)) (declare (dylan-results elt))
  (setf (head (%elements history)) elt))

(defmethod history-elements-equal?
    ((history <basic-history>) elt1 elt2) (declare (dylan-results (equal? <boolean>)))
  (equal ; Note that on strings, this does a case-sensitive comparison
  elt1 elt2))

; Is this element visible in the history?  The default answer is yes
(defmethod history-element-visible?
    ((history <basic-history>) elt) (declare (dylan-results (visible? <boolean>)))
  (ignore elt)
  t)

(defmethod reset-history
    ((history <basic-history>)) (declare (dylan-results))
  (with-lock (%lock history)
    (setf (%elements history) (list))
    (setf (%current-length history) 0)
    (setf (%position history) 0)
    (setf (%rotation history) 0)
    (setf (%temporary-element history) nil)
    (initialize-yank-state history)))


;/ Kill ring history

(defclass <kill-history> (<basic-history>) ((dylan-slot
  keyword :yank-state = :|clipboard|)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<kill-history>))
(define-domain initialize sealed <kill-history>)

(defmethod initialize-yank-state
    ((history <kill-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%yank-state history) :|clipboard|))


;/ Kill ring elements

(defmethod history-element-size
    ((elt <byte-string>)) (declare (dylan-results (size <integer>)))
  (size elt))

(defmethod history-element-size
    ((elt <interval>)) (declare (dylan-results (size <integer>)))
  (count-characters elt))


(defmethod merge-history-elements
    ((elt1 <byte-string>) (elt2 <byte-string>))
 (declare (dylan-results (result <byte-string>)))
  (concatenate-as <byte-string> elt1 elt2))

(defmethod merge-history-elements
    ((elt1 <byte-string>) (elt2 <interval>))
 (declare (dylan-results (result <byte-string>)))
  (concatenate-as <byte-string> elt1 (as <byte-string> elt2)))

(defmethod merge-history-elements
    ((elt1 <interval>) (elt2 <byte-string>))
 (declare (dylan-results (result <byte-string>)))
  (concatenate-as <byte-string> (as <byte-string> elt1) elt2))

; Note that this doesn't copy the intervals!
(defmethod merge-history-elements
    ((elt1 <interval>) (elt2 <interval>)) (declare (dylan-results (result <interval>)))
  (let ((end1 (interval-end-bp elt1))) (declare (dylan-type end1 <basic-bp>)))
  (let ((start2 (interval-start-bp elt2))) (declare (dylan-type start2 <basic-bp>)))
  (cond ((equal (bp-character end1) #\Newline)
    (let ((last1 (bp-line end1))))
    (let ((first2 (bp-line start2))))
    (setf (funcall ; Link up the two intervals
    line-next last1) first2)
    (setf (line-previous first2) last1)
    (setf (interval-end-bp elt1) (interval-end-bp elt2)))
  (t
    (let ((bp (insert! end1 elt2))))
    (move-bp! end1 (bp-line bp) (bp-index bp))))
  elt1)


;/ Higher level kill ring functions

(defmethod add-to-kill-ring
    ((kill-ring <kill-history>) (object (type-union <basic-interval> <string>))
     &key (merge? nil) (reverse? nil)) (declare (dylan-results elt))
  (let ((top-elt (and merge? (history-top kill-ring)))))
  (let ((new-elt (cond ((instance? object <string>)
        object)
      (t
        (let ((interval object)) (declare (dylan-type interval <basic-interval>)))        ; force tighter type...
        (cond ((eq (bp-line (interval-start-bp interval)) (bp-line (interval-end-bp interval)))
          (as <byte-string> interval))                        ; more efficient for simple things...
        (t
          (copy-interval interval))))))))
  (let ((new-elt (cond (top-elt
        (cond (reverse?
          (merge-history-elements new-elt top-elt))
        (t
          (merge-history-elements top-elt new-elt))))
      (t
        new-elt)))))
  (cond (top-elt
    (setf (history-top kill-ring) new-elt))
  (t
    (history-push kill-ring new-elt)))
  new-elt)

; This does the "next" kind of yank depending on the history's yank state
(defmethod yank-from-kill-ring
    ((kill-ring <kill-history>) (window <basic-window>)
     &key index)
 (declare (dylan-results (elt (false-or (type-union <basic-interval> <string>)))))
  (let ((policy (editor-policy (frame-editor (window-frame window))))))
  (let ((clipboard? (clipboard-policy policy))))
  (let ((clipboard (and clipboard? (get-from-clipboard window <byte-string>)))))
  (let ((state (%yank-state kill-ring))))
  (dylan-case
    (and (and clipboard? (eq state :|clipboard|)) (not index)) =>
      (setf (%yank-state kill-ring) :|yank|)
      clipboard
    (eq state :|yank-next|) =>
      (yank-next-from-history kill-ring :index (or index 1))
    otherwise =>
      (setf (%yank-state kill-ring) :|yank-next|)
      (let ((elt (yank-from-history kill-ring :index (or index 1)))))
      (cond ((and clipboard? (equal elt clipboard))
        (yank-next-from-history kill-ring :index (or index 1)))
      (t
        elt))))
