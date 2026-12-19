;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Scroll bars

(define-protocol <<scrolling-protocol>>
  function (scroll-down-line gadget :: <abstract-gadget>) (=>)
  function (scroll-up-line gadget :: <abstract-gadget>) (=>)
  function (scroll-down-page gadget :: <abstract-gadget>) (=>)
  function (scroll-up-page gadget :: <abstract-gadget>) (=>)
  function (scroll-to-position gadget :: <abstract-gadget> position) (=>)
  function (note-scroll-bar-changed scroll-bar :: <scroll-bar>) (=>))

; Scroll bar definition
(defclass <scroll-bar>
  (<oriented-gadget-mixin>
   <slug-gadget-mixin>
   <changing-value-gadget-mixin>
   <basic-value-gadget>) ((dylan-slot
  sealed slot %scrolling-sheets :: <list> = #()) (dylan-slot
  keyword :value-changing-callback = scroll-attached-sheets) (dylan-slot
  keyword :value-changed-callback = scroll-attached-sheets)) (declare (dylan-modifiers open abstract)))

(defmethod attach-scroll-bar
    ((sheet <scrolling-sheet-mixin>) (scroll-bar <scroll-bar>)) (declare (dylan-results))
  (setf (%scrolling-sheets scroll-bar) (add-new! (%scrolling-sheets scroll-bar) sheet)))

(defmethod detach-scroll-bar
    ((sheet <scrolling-sheet-mixin>) (scroll-bar <scroll-bar>)) (declare (dylan-results))
  (setf (%scrolling-sheets scroll-bar) (remove! (%scrolling-sheets scroll-bar) sheet)))


;/ The rest of <scrolling-sheet-mixin>...

(defmethod sheet-horizontal-scroll-bar-setter
    ((scroll-bar (false-or <scroll-bar>)) (sheet <scrolling-sheet-mixin>))
 (declare (dylan-results (scroll-bar (false-or <scroll-bar>))))
  (let ((old-scroll-bar (sheet-horizontal-scroll-bar sheet))))
  (unless (eq scroll-bar old-scroll-bar)
    (and old-scroll-bar (detach-scroll-bar sheet old-scroll-bar))
    (setf (%horizontal-scroll-bar sheet) scroll-bar)
    (and scroll-bar (attach-scroll-bar sheet scroll-bar)))
  scroll-bar)

(defmethod sheet-vertical-scroll-bar-setter
    ((scroll-bar (false-or <scroll-bar>)) (sheet <scrolling-sheet-mixin>))
 (declare (dylan-results (scroll-bar (false-or <scroll-bar>))))
  (let ((old-scroll-bar (sheet-vertical-scroll-bar sheet))))
  (unless (eq scroll-bar old-scroll-bar)
    (and old-scroll-bar (detach-scroll-bar sheet old-scroll-bar))
    (setf (%vertical-scroll-bar sheet) scroll-bar)
    (and scroll-bar (attach-scroll-bar sheet scroll-bar)))
  scroll-bar)


;/ Scroll bar updating

(defmethod update-scroll-bar
    ((scroll-bar <scroll-bar>)
     (contents-start <integer>) (contents-end <integer>)
     (visible-start <integer>) (visible-end <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (scroll-range scroll-start scroll-end increment) (range-values (gadget-value-range scroll-bar)))
  (ignore scroll-range)
  (let ((new-value visible-start)))
  (let ((new-size (+ (- visible-end visible-start) increment))))
  (let ((new-range (cond ((and (equal scroll-start contents-start)
          (equal scroll-end contents-end))
        (gadget-value-range scroll-bar))
      (t
        (range :from contents-start :to contents-end))))))
  ; We do this "the internal way" to avoid flashing the scroll bar
  ; in the back end, which would happen if we individually updated
  ; the range, then the value, then the slug size
  (when (or (or (not (equal (gadget-value scroll-bar) new-value))
        (not (equal (gadget-slug-size scroll-bar) new-size)))
        (not (equal (gadget-value-range scroll-bar) new-range)))
    (setf (%value scroll-bar) new-value)
    (setf (%slug-size scroll-bar) new-size)
    (setf (%value-range scroll-bar) new-range)
    (note-scroll-bar-changed scroll-bar)))

(defmethod note-scroll-bar-changed
    ((gadget <scroll-bar>)) (declare (dylan-results))
  nil)

(defmethod scroll-attached-sheets
    ((scroll-bar <scroll-bar>)) (declare (dylan-results))
  (loop for sheet in scroll-bar . %scrolling-sheets do
    (let ((_size (gadget-slug-size scroll-bar))))
    (let ((_start (gadget-value scroll-bar))))
    (let ((_end (+ _start _size))))
    (multiple-value-bind (vleft vtop vright vbottom) (sheet-visible-range sheet))
    (dylan-select gadget-orientation (scroll-bar)
      :|vertical| =>
        (set-sheet-visible-range sheet vleft _start vright _end)
      :|horizontal| =>
        (set-sheet-visible-range sheet _start vtop _end vbottom))))

(defmethod line-scroll-amount
    ((scroll-bar <scroll-bar>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (let ((sheets (%scrolling-sheets scroll-bar))))
  (dylan-case
    (not (empty? sheets)) =>
      (let ((amount $maximum-integer)) (declare (dylan-type amount <integer>)))
      (loop for sheet in sheets do
        (let ((sheet-amount (line-scroll-amount sheet orientation))))
        (setf amount (min amount sheet-amount)))
      amount
    otherwise =>
      ; Scroll bar is not attached through a scroller,
      ; so see if we can find a plausible client sheet
      (let ((client (gadget-client scroll-bar))))
      (cond ((and (sheet? client) (not (instance? client <scroller>)))
        (line-scroll-amount client orientation))
      (t
        (max (floor (* (gadget-value-increment scroll-bar) 3)) 10)))))

(defmethod page-scroll-amount
    ((scroll-bar <scroll-bar>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (let ((sheets (%scrolling-sheets scroll-bar))))
  (dylan-case
    (not (empty? sheets)) =>
      (let ((amount $maximum-integer)) (declare (dylan-type amount <integer>)))
      (loop for sheet in sheets do
        (let ((sheet-amount (page-scroll-amount sheet orientation))))
        (setf amount (min amount sheet-amount)))
      amount
    otherwise =>
      (let ((client (gadget-client scroll-bar))))
      (cond ((and (sheet? client) (not (instance? client <scroller>)))
        (page-scroll-amount client orientation))
      (t
        (floor (gadget-slug-size scroll-bar))))))

(defmethod scroll-by-pixels
    ((scroll-bar <scroll-bar>) (pixels <integer>)) (declare (dylan-results))
  (let ((old-value (gadget-value scroll-bar))))
  (let ((increment (gadget-value-increment scroll-bar))))
  (let ((new-pixel-position (+ (floor/ old-value (cond ((equal increment 0) 1) (t increment))) pixels))))
  (let ((new-value (dylan-select increment by instance?
        <integer> => (floor (* new-pixel-position increment))
        <real> => (* new-pixel-position increment)))))
  (setf (gadget-value scroll-bar :do-callback? t) new-value))

(defmethod scroll-up-line ((scroll-bar <scroll-bar>)) (declare (dylan-results))
  (scroll-by-pixels scroll-bar (- (gadget-line-scroll-amount scroll-bar))))

(defmethod scroll-down-line ((scroll-bar <scroll-bar>)) (declare (dylan-results))
  (scroll-by-pixels scroll-bar (gadget-line-scroll-amount scroll-bar)))

(defmethod scroll-up-page ((scroll-bar <scroll-bar>)) (declare (dylan-results))
  (scroll-by-pixels scroll-bar (- (gadget-page-scroll-amount scroll-bar))))

(defmethod scroll-down-page ((scroll-bar <scroll-bar>)) (declare (dylan-results))
  (scroll-by-pixels scroll-bar (gadget-page-scroll-amount scroll-bar)))

(defmethod scroll-to-position
    ((scroll-bar <scroll-bar>) (value <real>)) (declare (dylan-results))
  (setf (gadget-value scroll-bar :do-callback? t) value))

(defmethod scroll-to-position
    ((scroll-bar <scroll-bar>) (value (eql :|top|))) (declare (dylan-results))
  (setf (gadget-value scroll-bar :do-callback? t) (gadget-start-value scroll-bar)))

(defmethod scroll-to-position
    ((scroll-bar <scroll-bar>) (value (eql :|bottom|))) (declare (dylan-results))
  (let ((size (gadget-slug-size scroll-bar))))
  (setf (gadget-value scroll-bar :do-callback? t)
    (- (gadget-end-value scroll-bar) size)))
