;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Emacs-style incremental searching

(defstruct isearch-entry query direction match failed wrapped)
(defstruct (incremental-search (:constructor %make-incremental-search))
  buffer origin previous entries wrap)

(defun start-incremental-search (point direction &optional (previous "") (wrap t))
  (%make-incremental-search :buffer (bp-buffer point) :origin (copy-bp point :moving t)
                            :previous previous :wrap wrap
                            :entries (list (make-isearch-entry :query "" :direction direction))))

(defun isearch-current (search)
  (first (incremental-search-entries search)))

(defun finish-incremental-search (search)
  (kill-bp! (incremental-search-origin search))
  (isearch-entry-query (isearch-current search)))

(defun isearch-backspace (search)
  (when (rest (incremental-search-entries search))
    (pop (incremental-search-entries search)))
  (isearch-current search))

(defun isearch-recover (search)
  (loop while (isearch-entry-failed (isearch-current search))
        do (pop (incremental-search-entries search)))
  (isearch-current search))

; Ordinary characters extend the search. Repeating the same direction moves
; to the next occurrence, and repeating a failed search tries from the other end.
(defun continue-incremental-search (search &key text direction prepend)
  (let* ((entry (isearch-current search))
         (old (isearch-entry-query entry))
         (direction (or direction (isearch-entry-direction entry)))
         (backward (eq direction :backward))
         (query (cond ((and text prepend) (concatenate 'string text old))
                      (text (concatenate 'string old text))
                      ((plusp (length old)) old)
                      (t (incremental-search-previous search))))
         (buffer (incremental-search-buffer search))
         (source (buffer-text buffer))
         (origin (bp->char-index (incremental-search-origin search)))
         (match (isearch-entry-match entry))
         (size (length query))
         (failed (isearch-entry-failed entry))
         (wrapped (and (not text) failed (incremental-search-wrap search)))
         (bound (cond (wrapped (if backward (length source) 0))
                      ((null match) origin)
                      ((and backward prepend) (+ match (length old)))
                      (backward (if text (+ match size) (+ match size -1)))
                      (text match)
                      (t (1+ match))))
         (bound (clamp-search-index bound source))
         (next (and (plusp size)
                    (not (and failed (or text (not wrapped)) (eq direction (isearch-entry-direction entry))))
                    (if backward
                        (search query source :test #'char-equal :from-end t :end2 bound)
                        (search query source :test #'char-equal :start2 bound)))))
    (let ((result (make-isearch-entry :query query :direction direction
                                      :match (or next match) :wrapped wrapped
                                      :failed (and (plusp size) (null next)))))
      (push result (incremental-search-entries search))
      result)))

(defun clamp-search-index (index string)
  (max 0 (min index (length string))))
