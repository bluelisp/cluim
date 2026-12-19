;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

(defun line-start (line) (make-bp line 0))
(defun line-end (line) (make-bp line (line-length line)))

(defun start-of-line-p (point) (zerop (bp-index point)))
(defun end-of-line-p (point) (= (bp-index point) (line-length (bp-line point))))

(defmethod increment-bp! ((point bp) &key (fixup t) (interval (bp-buffer point)))
  (let ((limit (interval-end-bp interval)) (line (bp-line point)))
    (cond ((not (bp< point limit)) (and fixup limit))
          ((end-of-line-p point) (move-bp! point (line-next line) 0))
          (t (move-bp! point line (1+ (bp-index point)))))))
(defun decrement-bp! (point &key (fixup t) (interval (bp-buffer point)))
  (let ((limit (interval-start-bp interval)) (line (bp-line point)))
    (cond ((not (bp< limit point)) (and fixup limit))
          ((start-of-line-p point)
           (let ((prev (line-previous line))) (move-bp! point prev (line-length prev))))
          (t (move-bp! point line (1- (bp-index point)))))))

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
(defun move-forward-or-backward! (point predicate reverse &key (fixup t) (interval (bp-buffer point)))
  (unless (bp-within-interval-p point interval) (error "Point is outside the motion interval."))
  (let ((limit (if reverse (interval-start-bp interval) (interval-end-bp interval))))
    (loop until (bp= point limit)
          do (when reverse (decrement-bp! point :interval interval))
             (multiple-value-bind (match exclude) (funcall predicate (bp-character point))
               (when match
                 (when (if reverse exclude (not exclude)) (increment-bp! point :interval interval))
                 (return-from move-forward-or-backward! point)))
             (unless reverse (increment-bp! point :interval interval)))
    (when fixup point)))

(defun word-character-p (character syntax)
  (and character (= +word-alphabetic+ (character-syntax character syntax))))

; First move over break characters, then move over all word constituents
; until a break character is hit.
(defun move-over-constituents (point count syntax interval fixup)
  (check-type count integer)
  (unless (bp-within-interval-p point interval) (error "Point is outside the motion interval."))
  (let* ((forward (plusp count))
         (limit (if forward (interval-end-bp interval) (interval-start-bp interval)))
         (direction (if forward #'increment-bp! #'decrement-bp!))
         (character (if forward #'bp-character #'bp-character-before))
         (cursor (copy-bp point :moving nil)))
    (dotimes (index (abs count))
      (when (bp= cursor limit)
        (unless fixup (return-from move-over-constituents nil))
        (return))
      (loop until (or (bp= cursor limit) (word-character-p (funcall character cursor) syntax))
            do (funcall direction cursor :interval interval))
      (loop until (or (bp= cursor limit) (not (word-character-p (funcall character cursor) syntax)))
            do (funcall direction cursor :interval interval)))
    (unless (bp= point cursor) (move-bp! point (bp-line cursor) (bp-index cursor)))
    point))

(defun move-over-words (point count &key (fixup t) (interval (bp-buffer point)))
  "Move POINT across COUNT words. Negative counts move toward the buffer start."
  (move-over-constituents point count (word-syntax-table (buffer-major-mode (bp-buffer point)))
                         interval fixup))

(defun move-over-atoms (point count &key (fixup t) (interval (bp-buffer point)))
  (move-over-constituents point count (atom-syntax-table (buffer-major-mode (bp-buffer point)))
                         interval fixup))

; Move over characters across line breaks, respecting the supplied interval.
(defun move-over-characters (point count &key (fixup t) (interval (bp-buffer point)))
  (check-type count integer)
  (multiple-value-bind (start end) (bounds interval)
    (unless (bp-within-interval-p point interval) (error "Point is outside the motion interval."))
    (let* ((position (+ (bp->char-index point) count))
           (lower (bp->char-index start)) (upper (bp->char-index end)))
      (when (or fixup (<= lower position upper))
        (let ((destination (char-index->bp (bp-buffer point) (max lower (min position upper)))))
          (unless (bp= point destination)
            (move-bp! point (bp-line destination) (bp-index destination)))
          point)))))

(defun move-over-lines (point count &key (fixup t) (interval (bp-buffer point))
                                        (skip-test #'line-for-display-only-p))
  (check-type count integer)
  (unless (bp-within-interval-p point interval) (error "Point is outside the motion interval."))
  (unless (zerop count)
    (let* ((backward (minusp count))
           (step (if backward #'line-previous #'line-next))
           (line (bp-line point))
           (limit (bp-line (if backward (interval-start-bp interval) (interval-end-bp interval)))))
      (dotimes (index (abs count))
        (when (eq line limit)
          (unless fixup (return-from move-over-lines nil))
          (return))
        (loop do (setf line (funcall step line))
              until (or (eq line limit) (null skip-test) (not (funcall skip-test line)))))
      (move-bp! point line (if (and backward (eq line limit))
                               (bp-index (interval-start-bp interval)) 0))))
  point)

;/ "Skipping" over things

(defun forward-over! (point chars &key (fixup t) (interval (bp-buffer point)))
  (move-forward-or-backward! point (lambda (character) (values (not (find character chars)) t))
                            nil :fixup fixup :interval interval))

(defun forward-over (point chars &rest keys &key fixup interval)
  (declare (ignore fixup interval))
  (apply #'forward-over! (copy-bp point :moving nil) chars keys))

; If none of the chars are found, then
;  - if 'fixup?' is #t, the return value is the passed-in BP
;  - if 'fixup?' is #f, the return value is #f
(defun forward-until (point chars &key (fixup t) (interval (bp-buffer point)))
  (or (move-forward-or-backward! (copy-bp point :moving nil)
                                 (lambda (character) (values (find character chars) t))
                                 nil :fixup nil :interval interval)
      (and fixup point)))

(defun backward-over! (point chars &key (fixup t) (interval (bp-buffer point)))
  (move-forward-or-backward! point (lambda (character) (values (not (find character chars)) t))
                            t :fixup fixup :interval interval))

(defun backward-over (point chars &rest keys &key fixup interval)
  (declare (ignore fixup interval))
  (apply #'backward-over! (copy-bp point :moving nil) chars keys))

; If none of the chars are found, then
;  - if 'fixup?' is #t, the return value is the passed-in BP
;  - if 'fixup?' is #f, the return value is #f
(defun backward-until (point chars &key (fixup t) (interval (bp-buffer point)))
  (or (move-forward-or-backward! (copy-bp point :moving nil)
                                 (lambda (character) (values (find character chars) t))
                                 t :fixup nil :interval interval)
      (and fixup point)))

;/ Some other useful region-oriented stuff

(defgeneric do-atom-under-bp (mode point))

; Returns a pair of new BPs that delimit the atom
(defun atom-under-bp (point)
  (do-atom-under-bp (buffer-major-mode (bp-buffer point)) point))

(defmethod do-atom-under-bp ((mode major-mode) point)
  (let* ((interval (or (bp-node point) (bp-buffer point)))
         (before (bp-character-before point))
         (start (if (and (bp< (interval-start-bp interval) point)
                         (word-character-p before (atom-syntax-table mode)))
                    (move-over-atoms (copy-bp point :moving nil) -1 :interval interval)
                    (forward-over point '(#\Space #\Tab #\Page) :interval interval)))
         (end (move-over-atoms (copy-bp start :moving nil) 1 :interval interval)))
    (values start end)))

;/ Indices to BP's and vice-versa

; Note that this can hack both buffers and sections
(defun line-index->bp (object index &key (skip-test #'line-for-display-only-p))
  (check-type index (integer 0))
  (block found
    (do-lines (lambda (line start end last)
                (declare (ignore end last))
                (when (zerop index) (return-from found (make-bp line start)))
                (decf index))
              object :skip-test skip-test)
    nil))

(defun line-index->line (object index &key (skip-test #'line-for-display-only-p))
  (let ((point (line-index->bp object index :skip-test skip-test)))
    (when point (bp-line point))))

(defun line->line-index (object line &key (skip-test #'line-for-display-only-p))
  (block found
    (let ((index 0))
      (do-lines (lambda (candidate start end last)
                  (declare (ignore start end last))
                  (when (eq candidate line) (return-from found index))
                  (incf index))
                object :skip-test skip-test))
    nil))

(defun bp->line-index (point &key (skip-test #'line-for-display-only-p))
  (line->line-index (bp-buffer point) (bp-line point) :skip-test skip-test))
