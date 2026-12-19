;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Motion primitives

;/ Note that since these functions cons up simple BPs to hold their
;/ intermediate results, there is an implicit assumption that *buffer*
;/ is bound to the appropriate buffer.  Beware!

(defun start-of-line?
    ((bp <basic-bp>)) (declare (dylan-modifiers inline)) (declare (dylan-results (start? <boolean>)))
  (equal (bp-index bp) 0))

; Make a new BP that points to the start of the line
(defun line-start
    ((line <basic-line>)) (declare (dylan-modifiers inline)) (declare (dylan-results (bp <basic-bp>)))
  (make <simple-bp> :line line :index 0))


(defun end-of-line?
    ((bp <basic-bp>)) (declare (dylan-modifiers inline)) (declare (dylan-results (end? <boolean>)))
  (equal (bp-index bp) (line-length (bp-line bp))))

; Make a new BP that points to the start of the line
(defun line-end
    ((line <basic-line>)) (declare (dylan-modifiers inline)) (declare (dylan-results (bp <basic-bp>)))
  (make <simple-bp> :line line :index (line-length line)))


; When 'fixup?' is #t, then this (and all the functions herein) will return
; the bounding BP when we get out of range; otherwise this will return #f.
; The bounding interval is usually the buffer, but it can be changed by
; supplying the 'interval' argument.
; NB: this doesn't detect the case when BP argument is not in range.  That
; should be done at a higher level.
(defmethod increment-bp!
    ((bp <basic-bp>) &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((limit (interval-end-bp interval))) (declare (dylan-type limit <basic-bp>)))
  (dylan-case
    (equal bp limit) =>
      (and fixup? limit)
    (end-of-line? bp) =>
      ; NB: always skips structural diagram lines!
      (let ((next (line-next-in-buffer (bp-line bp) (bp-buffer bp)))))
      (cond (next
        (move-bp! bp next 0))
      (t
        (when fixup? (move-bp! bp (bp-line limit) (bp-index limit)))))
    otherwise =>
      (move-bp! bp (bp-line bp) (+ (bp-index bp) 1))))

(defmethod decrement-bp!
    ((bp <basic-bp>) &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((limit (interval-start-bp interval))) (declare (dylan-type limit <basic-bp>)))
  (dylan-case
    (equal bp limit) =>
      (and fixup? limit)
    (start-of-line? bp) =>
      ; NB: always skips structural diagram lines!
      (let ((prev (line-previous-in-buffer (bp-line bp) (bp-buffer bp)))))
      (cond (prev
        (move-bp! bp prev (line-length prev)))
      (t
        (when fixup? (move-bp! bp (bp-line limit) (bp-index limit)))))
    otherwise =>
      (move-bp! bp (bp-line bp) (- (bp-index bp) 1))))


;/ Higher level motion utilities

; Move the BP forward or backward in the buffer until the predicate
; returns #t.  The predicate gets called with one argument, the character
; at the BP.  The predicate actually returns a second value: #t means
; that the matching character should not be included in the motion.  For
; example, 'rubout-list' uses a predicate that succeeds for whitespace
; if no parens have been seen and the result does not want to include the
; space, but which succeeds on a balancing open-paren and the result does
; want to include the open-paren.
; NB: modifies the BP argument!
;--- This should be sped up by separating the forward and reverse cases,
;--- and inlining the calls to 'bp-character' and 'increment/decrement-bp!'
(defmethod move-forward-or-backward!
    ((bp <basic-bp>) (predicate <function>) (reverse? <boolean>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
  (cond ((equal bp limit)
    (and fixup? limit))
  (t
    (block return
      (let ((bp bp)) (declare (dylan-type bp (false-or <basic-bp>))))
      (when reverse?
        (setf bp (decrement-bp! bp :fixup? fixup? :interval interval)))
      (loop while bp do
        (let ((char (bp-character bp))))
        (multiple-value-bind (match? dont-include?) (predicate char))
        (when match?
          (return (cond ((equal dont-include? reverse?)
                   (increment-bp! bp :fixup? fixup? :interval interval))
                 (t
                   bp))))
        (unless reverse?
          (setf bp (increment-bp! bp :fixup? fixup? :interval interval)))
        (when (equal bp limit)
          (return (and fixup? limit)))
        (when reverse?
          (setf bp (decrement-bp! bp :fixup? fixup? :interval interval))))))))


; This, and all the other 'move-over-...' functions return a new BP
(defmethod move-over-characters
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((bp (copy-bp bp))) (declare (dylan-type bp <basic-bp>)))
    (unless (equal n 0)
      (let ((reverse? (< n 0))))
      (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (local (local-method true (ch)
              (ignore ch)
              (values t nil)))
      (loop for i :: <integer> from 0 below abs (n) do
        (when (equal bp limit)
          (return (and fixup? limit)))
        (move-forward-or-backward! bp true reverse? :interval interval)))
    bp))


; The idea is to first move over break characters, then move over all
; word constituents until a break character is hit
(defmethod move-over-words
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((bp (copy-bp bp))) (declare (dylan-type bp <basic-bp>)))
    (unless (equal n 0)
      (let ((reverse? (< n 0))))
      (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (local (local-method word-break-char? ((ch <byte-character>))
              (values (not (eq (word-syntax ch) $word-alphabetic)) t))
            (local-method word-char? ((ch <byte-character>))
              (values (eq (word-syntax ch) $word-alphabetic) t)))
      (loop for i :: <integer> from 0 below abs (n) do
        (when (equal bp limit)
          (return (and fixup? limit)))
        (move-forward-or-backward! bp word-char? reverse? :interval interval)
        (unless (equal bp limit)
          (move-forward-or-backward! bp word-break-char? reverse? :interval interval))))
    bp))


(defmethod move-over-atoms
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((bp (copy-bp bp))) (declare (dylan-type bp <basic-bp>)))
    (unless (equal n 0)
      (let ((reverse? (< n 0))))
      (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (local (local-method atom-break-char? ((ch <byte-character>))
              (values (not (eq (atom-syntax ch) $atom-alphabetic)) t))
            (local-method atom-char? ((ch <byte-character>))
              (values (eq (atom-syntax ch) $atom-alphabetic) t)))
      (loop for i :: <integer> from 0 below abs (n) do
        (when (equal bp limit)
          (return (and fixup? limit)))
        (move-forward-or-backward! bp atom-char? reverse? :interval interval)
        (unless (equal bp limit)
          (move-forward-or-backward! bp atom-break-char? reverse? :interval interval))))
    bp))


(defmethod move-over-lists
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((bp (copy-bp bp))) (declare (dylan-type bp <basic-bp>)))
    (unless (equal n 0)
      (let ((reverse? (< n 0))))
      (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (local (local-method true (ch)
              (ignore ch)
              (values t nil))
            (local-method non-whitespace? ((ch <byte-character>))
              (cond ((any-whitespace-char? ch) (values nil nil))
              (t (values t t)))))
      (loop for i :: <integer> from 0 below abs (n) do
        (when (equal bp limit)
          (return (and fixup? limit)))
        (move-forward-or-backward! bp non-whitespace? reverse? :interval interval)
        (unless (equal bp limit)
          (let ((start-char (cond (reverse? (bp-character-before bp)) (t (bp-character bp))))))
          (when (and (not reverse?) (eq (list-syntax start-char) $list-single-quote))
            (move-forward-or-backward! bp true t :interval interval)
            (move-forward-or-backward! bp true t :interval interval)
            (setf start-char (bp-character bp)))
          (let ((syntax (list-syntax start-char))))
          (let ((nbp (dylan-case
                (eq syntax $list-double-quote) =>
                  (move-over-matching-thing! bp start-char reverse? :interval interval)
                (eq syntax (cond (reverse? $list-close) (t $list-open))) =>
                  (move-over-balanced-thing! bp start-char reverse? :interval interval)
                otherwise =>
                  (move-over-atom! bp reverse? :interval interval)))))
          (or nbp (return (and fixup? limit))))))
    bp))

; Helper function for 'move-over-lists', clobbers the BP
; This is for moving over pairs of quotes (single or double)
;--- This needs to handle $list-escape
(defmethod move-over-matching-thing!
    ((bp <basic-bp>) (char <byte-character>) (reverse? <boolean>)
     &key (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
  (local (local-method true (ch)
          (ignore ch)
          (values t nil))
        (local-method matches-char? ((ch <byte-character>))
          (cond ((equal ch char) (values t nil))
          (t (values nil nil)))))
  (move-forward-or-backward! bp true reverse? :interval interval)
  (unless (equal bp limit)
    (move-forward-or-backward! bp matches-char? reverse? :interval interval))
  (let ((matched? (equal (cond (reverse? (bp-character bp)) (t (bp-character-before bp))) char))))
  (and matched? bp))

; Helper function for 'move-over-lists', clobbers the BP
; This is for moving over balanced pairs of (all kinds of) parentheses,
; while skipping any intervening quoted stuff
;--- This needs to handle $list-escape
(defmethod move-over-balanced-thing!
    ((bp <basic-bp>) (start-char <byte-character>) (reverse? <boolean>)
     &key (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((end-char (dylan-select start-char
        #\( => #\) #\) => #\(
        #\[ => #\] #\] => #\[
        #\{ => #\} #\} => #\{
        #\< => #\> #\> => #\<                ; for XML, e.g.
      ))) (declare (dylan-type end-char <byte-character>)))
  (let ((count 0)) (declare (dylan-type count <integer>)))
  (let ((quote nil)))
  (local (local-method matches-char? ((ch <byte-character>))
          (dylan-case
            (equal ch start-char) =>
              (when (not quote) (inc! count))
            (equal ch end-char) =>
              (when (not quote) (dec! count))
            (or (equal ch #\") (equal ch #\')) =>
              (dylan-case
                (equal ch quote) =>
                  (dec! count)
                  (setf quote nil)
                (not quote) =>
                  (inc! count)
                  (setf quote ch)
                otherwise =>
                  nil))
          (values (equal count 0) nil)))
  (move-forward-or-backward! bp matches-char? reverse? :interval interval)
  (let ((matched? (equal (cond (reverse? (bp-character bp)) (t (bp-character-before bp))) end-char))))
  (and matched? bp))

; Helper function for 'move-over-lists', clobbers the BP
(defmethod move-over-atom!
    ((bp <basic-bp>) (reverse? <boolean>)
     &key (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
  (local (local-method atom-break-char? ((ch <byte-character>))
          (values (not (eq (atom-syntax ch) $atom-alphabetic)) t))
        (local-method atom-char? ((ch <byte-character>))
          (values (eq (atom-syntax ch) $atom-alphabetic) t)))
  (move-forward-or-backward! bp atom-char? reverse? :interval interval)
  (unless (equal bp limit)
    (move-forward-or-backward! bp atom-break-char? reverse? :interval interval))
  bp)


(defmethod move-over-expressions
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (cond ((equal n 0)
    (copy-bp bp))
  (t
    (do-move-over-expressions (buffer-major-mode (bp-buffer bp))
                             bp n :fixup? fixup? :interval interval))))


; Note that, by default, we limit the motion to the node we're in
; n > 0 means move down (forward), n < 0 means move up (backward)
;--- This loses (slowly!) when there's no place further "up" or "down"
(defmethod move-up-or-down-lists
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (or (bp-node bp) (bp-buffer bp)))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((lbp (copy-bp bp))) (declare (dylan-type lbp <basic-bp>)))
    (unless (equal n 0)
      (let ((limit (cond ((< n 0) (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (multiple-value-bind (open close) (cond ((< n 0) (values $list-open $list-close))
          (t (values $list-close $list-open))))
      (local (local-method open-or-close? ((ch <byte-character>))
              (let ((syntax (list-syntax ch))))
              (values (or (eq syntax open) (eq syntax close)) nil)))
      (loop for i :: <integer> from 0 below abs (n) do
        (block break
          (loop while t do
            (when (equal lbp limit)
              (return (and fixup? limit)))
            (move-forward-or-backward! lbp open-or-close? (< n 0) :interval interval)
            (let ((char (bp-character lbp))))
            (cond ((eq (list-syntax char) close)
              (when (< n 0) (increment-bp! lbp :interval interval))
              (move-over-balanced-thing! lbp char (< n 0) :interval interval)
              (cond ((< n 0) (decrement-bp! lbp :interval interval))
              (t (increment-bp! lbp :interval interval))))
            (t
              (break)))))))
    lbp))

(defmethod move-up-or-down-expressions
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (or (bp-node bp) (bp-buffer bp)))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (cond ((equal n 0)
    (copy-bp bp))
  (t
    (do-move-up-or-down-expressions (buffer-major-mode (bp-buffer bp))
                                   bp n :fixup? fixup? :interval interval))))


(defmethod move-over-lines
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))
          (skip-test line-for-display-only?)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((buffer (bp-buffer bp))))
  (dylan-case
    (> n 0) =>
      (let ((last (bp-line (interval-end-bp interval)))) (declare (dylan-type last <basic-line>)))
      (block return
        (loop for i :: <integer> from 0 below n ,
             line = bp-line (bp)
               then line-next-in-buffer (line , buffer , :skip-test skip-test) do
          (when (or (not line) (eq line last))
            (return (and fixup? (line-start last))))
        finally
          (cond (line
            (return (line-start line)))
          (t
            (return (and fixup? (line-start last)))))))
    (< n 0) =>
      (let ((first (bp-line (interval-start-bp interval)))) (declare (dylan-type first <basic-line>)))
      (block return
        (loop for i :: <integer> from 0 below - n ,
             line = bp-line (bp)
               then line-previous-in-buffer (line , buffer , :skip-test skip-test) do
          (when (or (not line) (eq line first))
            (return (and fixup? (line-start first))))
        finally
          (cond (line
            (return (line-start line)))
          (t
            (return (and fixup? (line-start first)))))))
    otherwise =>
      (copy-bp bp)))


;/ "Skipping" over things

(defun forward-over
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers inline))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (forward-over! (copy-bp bp) chars :fixup? fixup? :interval interval))

(defmethod forward-over!
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method non-match? ((char <byte-character>))
          (cond ((member? char chars) (values nil nil))
          (t (values t t)))))
  (move-forward-or-backward! bp non-match? nil
                            :fixup? fixup? :interval interval))

(defmethod forward-over!
    ((bp <basic-bp>) (chars <simple-object-vector>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method non-match? ((char <byte-character>))
          (cond ((member? char chars) (values nil nil))
          (t (values t t)))))
  (move-forward-or-backward! bp non-match? nil
                            :fixup? fixup? :interval interval))


; If none of the chars are found, then
;  - if 'fixup?' is #t, the return value is the passed-in BP
;  - if 'fixup?' is #f, the return value is #f
(defmethod forward-until
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method match? ((char <byte-character>))
          (cond ((member? char chars) (values t t))
          (t (values nil nil)))))
  (let ((nbp (move-forward-or-backward! (copy-bp bp) match? nil
                                      :fixup? nil :interval interval))))
  (or nbp (and fixup? bp)))


(defun backward-over
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers inline))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (backward-over! (copy-bp bp) chars :fixup? fixup? :interval interval))

(defmethod backward-over!
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method non-match? ((ch <byte-character>))
          (cond ((member? ch chars) (values nil nil))
          (t (values t t)))))
  (move-forward-or-backward! bp non-match? t
                            :fixup? fixup? :interval interval))

(defmethod backward-over!
    ((bp <basic-bp>) (chars <simple-object-vector>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method non-match? ((ch <byte-character>))
          (cond ((member? ch chars) (values nil nil))
          (t (values t t)))))
  (move-forward-or-backward! bp non-match? t
                            :fixup? fixup? :interval interval))


; If none of the chars are found, then
;  - if 'fixup?' is #t, the return value is the passed-in BP
;  - if 'fixup?' is #f, the return value is #f
(defmethod backward-until
    ((bp <basic-bp>) (chars <sequence>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (local (local-method match? ((ch <byte-character>))
          (cond ((member? ch chars) (values t t))
          (t (values nil nil)))))
  (let ((nbp (move-forward-or-backward! (copy-bp bp) match? t
                                      :fixup? nil :interval interval))))
  (or nbp (and fixup? bp)))


;/ Some other useful region-oriented stuff

(defmethod definition-interval
    ((bp <basic-bp>)) (declare (dylan-results (interval (false-or <basic-interval>))))
  (do-definition-interval (buffer-major-mode (bp-buffer bp)) bp))

(defmethod relevant-function-interval
    ((bp <basic-bp>)) (declare (dylan-results (interval (false-or <basic-interval>))))
  (do-relevant-function-interval (buffer-major-mode (bp-buffer bp)) bp))


; Returns a pair of new BPs that delimit the atom
(defmethod atom-under-bp
    ((bp <basic-bp>)) (declare (dylan-results (sbp <basic-bp>) (ebp <basic-bp>)))
  (do-atom-under-bp (buffer-major-mode (bp-buffer bp)) bp))

(defmethod do-atom-under-bp
    ((mode <major-mode>) (bp <basic-bp>))
 (declare (dylan-results (sbp <basic-bp>) (ebp <basic-bp>)))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (let ((sbp (cond ((eq (atom-syntax (bp-character-before bp)) $atom-delimiter)
               (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
             (t
               (move-over-atoms bp -1 :interval node))))))
  (let ((ebp (move-over-atoms sbp 1 :interval node))))
  (values sbp ebp))

(defmethod select-atom-under-bp
    ((window <basic-window>) (bp <basic-bp>)) (declare (dylan-results))
  (when (text-line? (bp-line bp))
    (multiple-value-bind (sbp ebp) (atom-under-bp bp))
    (move-mark! sbp :window window)
    (move-point! ebp :window window)
    (queue-redisplay window $display-point)))


;/ Indices to BP's and vice-versa

(defmethod char-index->bp
    ((buffer <basic-buffer>) (index <integer>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (assert (>= index 0)
         "The character index must be non-negative")
  (block return
    (do-lines (lambda (line si ei last?)
               (ignore si ei last?)
               (cond ((> (+ (line-length line) 1) index)
                 (return (make <simple-bp> :line line :index index)))
               (t
                 (funcall ; '+ 1' to include the '\n' character...
                 dec! index (+ (line-length line) 1))))) buffer :skip-test skip-test)
    nil))

(defmethod bp->char-index
    ((bp <basic-bp>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (index <integer>)))
  (let ((buffer (bp-buffer bp))))
  (let ((interval (make-interval (interval-start-bp buffer) bp :in-order? t))))
  (count-characters interval :skip-test skip-test))

; Note that this can hack both buffers and sections
(defmethod line-index->line
    ((buffer (type-union <basic-buffer> <basic-section>)) (index <integer>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (line (false-or <basic-line>))))
  (assert (>= index 0)
         "The line index must be non-negative")
  (block return
    (do-lines (lambda (line si ei last?)
               (ignore si ei last?)
               (when (equal index 0)
                 (return line))
               (dec! index)) buffer :skip-test skip-test)
    nil))

(defmethod line->line-index
    ((buffer <basic-buffer>) (line <basic-line>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (index <integer>)))
  (let ((interval (make-interval (interval-start-bp buffer) (line-start line)
                               :in-order? t))))
  (- (count-lines interval :skip-test skip-test) 1))

(defmethod line->line-index
    ((section <basic-section>) (line <basic-line>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (index <integer>)))
  (let ((interval (make-interval (line-start (section-start-line section)) (line-start line)
                               :in-order? t))))
  (- (count-lines interval :skip-test skip-test) 1))

; Note that this can hack both buffers and sections
(defmethod line-index->bp
    ((buffer (type-union <basic-buffer> <basic-section>)) (index <integer>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((line (line-index->line buffer index :skip-test skip-test))))
  (and line (line-start line)))

(defmethod bp->line-index
    ((bp <basic-bp>)
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (index <integer>)))
  (let ((buffer (bp-buffer bp))))
  (let ((interval (make-interval (interval-start-bp buffer) bp
                               :in-order? t))))
  (- (count-lines interval :skip-test skip-test) 1))
