;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

(defclass language-mode (major-mode) ())

(defgeneric do-indent-line (mode line)
  (:documentation "Return the indentation, in spaces, for LINE or NIL to leave it alone."))

(defmethod do-indent-line ((mode major-mode) (line text-line)) nil)

(defun indentation-end (line)
  (let ((text (line-string line)))
    (or (position-if-not (lambda (c) (find c '(#\Space #\Tab))) text)
        (length text))))

(defun previous-source-line (line)
  (loop for previous = (line-previous line) then (line-previous previous)
        while previous
        when (< (indentation-end previous) (line-length previous))
          return previous))

(defun indentation-width (line)
  (loop with width = 0 for i below (indentation-end line)
        do (setf width (if (char= (char (line-string line) i) #\Tab)
                           (* 4 (1+ (floor width 4)))
                           (1+ width)))
        finally (return width)))

(defun indent-line! (point)
  (let* ((line (bp-line point))
         (indent (do-indent-line (buffer-major-mode (bp-buffer point)) line)))
    (when indent
      (replace-interval! (make-interval (line-start line) (make-bp line (indentation-end line)))
                         (make-string indent :initial-element #\Space)))))

(defun selected-lines (interval)
  (multiple-value-bind (start end) (bounds interval)
    (let* ((first (bp-line start))
           (last (if (and (not (bp= start end)) (zerop (bp-index end)))
                     (line-previous (bp-line end)) (bp-line end))))
      (make-interval (line-start first) (line-end last)))))

(defun replace-line-indentation (interval function)
  (let* ((lines (selected-lines interval))
         (text (with-output-to-string (stream)
                 (do-lines (lambda (line start end last)
                             (declare (ignore start end))
                             (let ((indent (funcall function line)))
                               (when indent (write-string (make-string indent :initial-element #\Space) stream))
                               (write-string (line-string line) stream :start (if indent (indentation-end line) 0))
                               (unless last (terpri stream))))
                           lines))))
    (replace-interval! lines text)))

(defgeneric do-indent-region (mode interval))
(defmethod do-indent-region ((mode major-mode) interval)
  (replace-line-indentation interval (lambda (line) (do-indent-line mode line))))

(defun indent-region! (interval)
  (do-indent-region (buffer-major-mode (interval-buffer interval)) interval))

(defun indent-rigidly! (interval count)
  "Change the indentation of the selected lines by COUNT columns."
  (check-type count integer)
  (unless (zerop count)
    (replace-line-indentation interval (lambda (line) (max 0 (+ (indentation-width line) count))))))

;/ Purely syntactic language-mode operations

(defstruct syntax-token start end kind key mate parent)

(defgeneric scan-source (mode text))

(defun source-space-p (character)
  (find character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun source-prefix-p (prefix text start)
  (let ((end (+ start (length prefix))))
    (and (<= end (length text)) (string= prefix text :start2 start :end2 end))))

(defun scan-quoted-text (text start &key escape)
  (let ((quote (char text start)))
    (loop for index from (1+ start) below (length text)
          for char = (char text index)
          when (char= char quote) return (1+ index)
          when (and escape (char= char escape)) do (incf index)
          finally (return (length text)))))

(defmethod scan-source ((mode major-mode) text)
  (scan-list-syntax mode text))

(defun scan-list-syntax (mode text)
  (let ((table (list-syntax-table mode)))
    (labels ((syntax (character) (character-syntax character table))
             (atom-end (start)
               (loop for index from start below (length text)
                     for code = (syntax (char text index))
                     when (= code +list-escape+) do (incf index)
                     else unless (member code (list +list-alphabetic+ +list-single-quote+))
                            return index
                     finally (return (length text)))))
      (loop with start = 0 while (< start (length text))
            for character = (char text start)
            for code = (syntax character)
            for kind = :atom
            for key = nil
            for end = (cond ((= code +list-double-quote+)
                             (setf kind :string)
                             (scan-quoted-text text start :escape #\\))
                            ((= code +list-open+)
                             (setf kind :open key character)
                             (1+ start))
                            ((= code +list-close+)
                             (setf kind :close key (cdr (assoc character '((#\) . #\() (#\] . #\[)
                                                                          (#\} . #\{) (#\> . #\<)))))
                             (1+ start))
                            (t (max (1+ start) (atom-end start))))
            unless (source-space-p character)
              collect (make-syntax-token :kind kind :key key :start start :end end)
            do (setf start end)))))

(defgeneric source-section-boundaries (mode text)
  (:documentation "Return sorted character offsets for the source sections after the first."))

(defmethod source-section-boundaries ((mode major-mode) text)
  (declare (ignore text))
  nil)

(defgeneric make-source-section (mode text))
(defmethod make-source-section ((mode major-mode) text)
  (make-section :text text))

(defun link-syntax-tokens (tokens)
  (let ((stack nil))
    (dolist (token tokens tokens)
      (setf (syntax-token-parent token) (first stack))
      (case (syntax-token-kind token)
        (:open (push token stack))
        (:close
         (when (and stack (equal (syntax-token-key token) (syntax-token-key (first stack))))
           (let ((open (pop stack)))
             (setf (syntax-token-mate open) token (syntax-token-mate token) open
                   (syntax-token-parent token) (first stack)))))))))

;; Cache by revision, since motion, indentation and browsing use the same
;; tokenization. An edit through any shared view advances the buffer's tick.
(defstruct source-parse mode tick tokens)
(defgeneric parse-source (buffer))
(defmethod parse-source ((buffer buffer))
  (let ((mode (buffer-major-mode buffer)) (tick (buffer-modification-tick buffer))
        (parse (slot-value buffer 'parse)))
    (unless (and parse (eq mode (source-parse-mode parse)) (= tick (source-parse-tick parse)))
      (setf parse (make-source-parse :mode mode :tick tick
                                    :tokens (link-syntax-tokens (scan-source mode (buffer-text buffer))))
            (slot-value buffer 'parse) parse))
    (source-parse-tokens parse)))

(defun move-over-source-tokens (point count tokens interval fixup require-balanced)
  (check-type count integer)
  (unless (bp-within-interval-p point interval)
    (error "Point is outside the motion interval."))
  (let* ((buffer (bp-buffer point))
         (index (bp->char-index point))
         (backward (minusp count))
         (limit (bp->char-index (if backward (interval-start-bp interval) (interval-end-bp interval)))))
    (dotimes (step (abs count))
      (let ((token (if backward
                       (find-if (lambda (token) (< (syntax-token-start token) index))
                                tokens :from-end t)
                       (find-if (lambda (token) (> (syntax-token-end token) index)) tokens))))
        (let* ((paired (and token
                             (if backward
                                 (and (eq :close (syntax-token-kind token)) (>= index (syntax-token-end token)))
                                 (and (eq :open (syntax-token-kind token)) (<= index (syntax-token-start token))))))
               (mate (when paired (syntax-token-mate token)))
               (target (and token (or mate (unless (and paired require-balanced) token))))
               (next (when target (if backward (syntax-token-start target) (syntax-token-end target)))))
          (unless (and next (if backward (>= next limit) (<= next limit)))
            (unless fixup (return-from move-over-source-tokens nil))
            (setf index limit)
            (return))
          (setf index next))))
    (let ((destination (char-index->bp buffer index)))
      (unless (bp= point destination)
        (move-bp! point (bp-line destination) (bp-index destination)))
      point)))

(defun move-over-expressions (point count &key (fixup t) (interval (bp-buffer point)))
  "Move POINT over COUNT source expressions. Negative counts move backward."
  (move-over-source-tokens point count (parse-source (bp-buffer point)) interval fixup nil))

(defun buffer-list-tokens (buffer)
  (link-syntax-tokens (scan-list-syntax (buffer-major-mode buffer) (buffer-text buffer))))

(defun move-over-lists (point count &key (fixup t) (interval (bp-buffer point)))
  "Move POINT over COUNT atoms or balanced lists according to the buffer's list syntax."
  (move-over-source-tokens point count (buffer-list-tokens (bp-buffer point)) interval fixup t))

(defun move-past-list-close (point)
  "Move POINT past the closing delimiter of the innermost enclosing list."
  (let* ((buffer (bp-buffer point))
         (index (bp->char-index point))
         (open (find-if (lambda (token)
                          (let ((mate (syntax-token-mate token)))
                            (and (eq (syntax-token-kind token) :open)
                                 (< (syntax-token-start token) index)
                                 mate
                                 (<= index (syntax-token-start mate)))))
                        (buffer-list-tokens buffer) :from-end t)))
    (when open
      (let ((end (char-index->bp buffer (syntax-token-end (syntax-token-mate open)))))
        (move-bp! point (bp-line end) (bp-index end))))))

(defun move-between-openers (point count tokens interval fixup)
  (check-type count integer)
  (unless (bp-within-interval-p point interval)
    (error "Point is outside the motion interval."))
  (let* ((buffer (bp-buffer point))
         (index (bp->char-index point))
         (backward (minusp count))
         (limit (bp->char-index (if backward (interval-start-bp interval) (interval-end-bp interval)))))
    (dotimes (step (abs count))
      (let ((open
              (if backward
                  (find-if (lambda (token)
                             (let ((mate (syntax-token-mate token)))
                               (and (eq (syntax-token-kind token) :open)
                                    (< (syntax-token-start token) index)
                                    (or (not mate) (<= index (syntax-token-start mate))))))
                           tokens :from-end t)
                  (find-if (lambda (token)
                             (and (eq (syntax-token-kind token) :open)
                                  (<= index (syntax-token-start token))))
                           tokens))))
        (let ((next (when open (if backward (syntax-token-start open) (syntax-token-end open)))))
          (unless (and next (if backward (>= next limit) (<= next limit)))
            (unless fixup (return-from move-between-openers nil))
            (setf index limit)
            (return))
          (setf index next))))
    (let ((destination (char-index->bp buffer index)))
      (unless (bp= point destination)
        (move-bp! point (bp-line destination) (bp-index destination)))
      point)))

(defun move-up-or-down-expressions (point count &key (fixup t) (interval (or (bp-node point) (bp-buffer point))))
  "Move POINT out to enclosing openers, or in past the next opener for positive COUNT."
  (move-between-openers point count (parse-source (bp-buffer point)) interval fixup))

(defun move-up-or-down-lists (point count &key (fixup t) (interval (or (bp-node point) (bp-buffer point))))
  "Move POINT into or out of a list according to the buffer's list syntax."
  (move-between-openers point count (buffer-list-tokens (bp-buffer point)) interval fixup))

(defmethod mode-command-binding ((mode language-mode) command-set gesture prefix)
  (or (call-next-method)
      (and (null prefix)
           (or (cdr (assoc gesture '(((:alt :right) . :forward-expression)
                                     ((:alt :left) . :backward-expression)
                                     ((:alt :up) . :up-expression)
                                     ((:alt :down) . :down-expression)
                                     ((:alt :prior) . :start-definition)
                                     ((:alt :next) . :end-definition)
                                     ((:alt :|)|) . :close-construct))
                           :test #'equal))
               (case (command-set-name command-set)
                 (:emacs
                  (cdr (assoc gesture '(((:control :alt :q) . :indent-expression)
                                        ((:control :alt :|\\|) . :indent-region)
                                        ((:control :alt :i) . :complete-name)
                                        ((:control :tab) . :insert-tab))
                              :test #'equal)))
                 ((:standard :windows)
                  (when (equal gesture '(:tab)) :indent-region)))))
      (case (command-set-binding command-set gesture prefix)
        (:forward-list :forward-expression)
        (:backward-list :backward-expression)
        (:up-list :up-expression)
        (:down-list :down-expression)
        (:delete-list :delete-expression)
        (:rubout-list :rubout-expression)
        (:transpose-lists :transpose-expressions))))

(defun syntax-indentation (line &key branch-p)
  (let* ((index (bp->char-index (line-start line)))
         (content (+ index (indentation-end line)))
         (tokens (parse-source (owner line)))
         (previous (find-if (lambda (token) (< (syntax-token-start token) index))
                            tokens :from-end t))
         (current (find content tokens :key #'syntax-token-start))
         (parent (and previous
                      (if (eq (syntax-token-kind previous) :open) previous
                          (syntax-token-parent previous)))))
    (when (and previous (> (syntax-token-end previous) index))
      ;; Inside a multi-line string, comment or tag.
      (return-from syntax-indentation nil))
    (when (and current (eq (syntax-token-kind current) :close))
      (setf parent (syntax-token-parent current)))
    (when (and branch-p current (funcall branch-p current) parent)
      (setf parent (syntax-token-parent parent)))
    (* 2 (loop for open = parent then (syntax-token-parent open) while open count open))))

(defgeneric do-comment-region (mode interval comment-p))

(defgeneric do-insert-comment (mode line &key column))

(defmethod do-insert-comment ((mode major-mode) line &key column)
  (declare (ignore line column))
  (error "Comments are unavailable in ~A mode." (mode-name mode)))

(defun insert-line-comment (line column opener &optional (closer ""))
  (let* ((end (line-end line))
         (padding (if column
                      (let ((width (loop with width = 0 for character across (line-string line)
                                         do (setf width (if (char= character #\Tab) (* 4 (1+ (floor width 4))) (1+ width)))
                                         finally (return width))))
                        (max 1 (- column width)))
                      0))
         (point (insert! end (concatenate 'string (make-string padding :initial-element #\Space) opener closer))))
    (move-over-characters point (- (length closer)))))

(defmethod do-comment-region ((mode major-mode) interval comment-p)
  (declare (ignore interval comment-p))
  (error "Comments are unavailable in ~A mode." (mode-name mode)))

(defun comment-region! (interval &key (comment t))
  (do-comment-region (buffer-major-mode (interval-buffer interval)) interval comment))

(defgeneric insert-closing-construct! (mode point))

(defmethod insert-closing-construct! ((mode major-mode) point)
  (declare (ignore point))
  (error "There is no closing construct in ~A mode." (mode-name mode)))

(defun unmatched-source-opener (point)
  (let ((index (bp->char-index point)))
    (find-if (lambda (token)
               (and (eq (syntax-token-kind token) :open)
                    (<= (syntax-token-end token) index)
                    (not (syntax-token-mate token))))
             (parse-source (bp-buffer point)) :from-end t)))
