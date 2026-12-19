;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)
;;; Keep edits in section coordinates. A buffer can display any subset of the
;;; affected sections, and each view relocates its own moving points.
(defstruct section-edit section start before after before-revision after-revision)
(defstruct change edits buffers)

(defun buffer-revisions (buffer)
  (mapcar (lambda (node) (section-revision (node-section node))) (buffer-nodes buffer)))

(defun buffer-modified-p (buffer)
  (with-deuce-edit-lock
    (not (equal (saved buffer) (buffer-revisions buffer)))))

(defun mark-buffer-saved (buffer)
  (with-deuce-edit-lock
    (setf (saved buffer) (buffer-revisions buffer)))
  buffer)

(defun make-text-edit (section start before after)
  (make-section-edit :section section :start start :before before :after after
                     :before-revision (section-revision section) :after-revision (gensym "SECTION-REVISION-")))

(defun make-section-edits (buffer start end text)
  (loop with insert-p = t
        for (node . rest) on (buffer-nodes buffer)
        for section = (node-section node)
        for size = (length (section-string section))
        for base = 0 then limit
        for limit = (+ base size)
        for left = (max 0 (- start base))
        for right = (min size (- end base))
        for insert-here = (and insert-p
                               (or (< start limit) (null rest)
                                   (and (= start limit)
                                        (not (section-read-only-p section))
                                        (section-read-only-p (node-section (first rest))))))
        when (or insert-here (< left right))
          collect (make-text-edit section left
                                  (subseq (section-string section) left (max left right))
                                  (if insert-here (copy-seq text) ""))
        when insert-here do (setf insert-p nil)
        until (and (not insert-p) (>= limit end))))

(defun affected-buffers (edits)
  (remove-duplicates
   (loop for edit in edits
         append (mapcar #'node-buffer (section-nodes (section-edit-section edit))))))

(defun edit-projection (buffer edits removed inserted)
  ;; Coalesce adjacent replacements so moving points follow the same rules as
  ;; they do for a replacement in a single section.
  (loop with ranges = nil
        for node in (buffer-nodes buffer)
        for section = (node-section node)
        for base = 0 then (+ base previous-size)
        for previous-size = (length (section-string section))
        for edit = (find section edits :key #'section-edit-section)
        when edit do
          (let* ((start (+ base (section-edit-start edit)))
                 (end (+ start (length (funcall removed edit))))
                 (text (funcall inserted edit))
                 (prior (first ranges)))
            (if (and prior (= start (second prior)))
                (setf (second prior) end (third prior) (concatenate 'string (third prior) text))
                (push (list start end text) ranges)))
        finally (return ranges)))

(defun check-projection (buffer ranges)
  (dolist (range ranges)
    (destructuring-bind (start end text) range
      (let ((a (char-index->bp buffer start)) (b (char-index->bp buffer end)))
        (check-diagram-splice a b text)
        (do-lines (lambda (line start end last)
                    (declare (ignore start end last))
                    (when (line-read-only-p line)
                      (error "Read-only line in ~A." (buffer-name buffer))))
                  (make-interval a b) :skip-test nil)))))

(defgeneric apply-change (buffer record &optional undo))

(defmethod apply-change ((buffer buffer) (record change) &optional undo)
  (when (buffer-read-only-p buffer)
    (error "Buffer ~A is read-only." (buffer-name buffer)))
  (let* ((removed (if undo #'section-edit-after #'section-edit-before))
         (inserted (if undo #'section-edit-before #'section-edit-after))
         (source-revision (if undo #'section-edit-after-revision #'section-edit-before-revision))
         (revision (if undo #'section-edit-before-revision #'section-edit-after-revision))
         (edits (change-edits record))
         (views (affected-buffers edits))
         (plans (loop for view in views collect
                      (cons view (edit-projection view edits removed inserted))))
         (destination nil))
    (dolist (edit edits)
      (let ((section (section-edit-section edit)))
        (when (section-read-only-p section) (error "The section is read-only."))
        (unless (eq (section-revision section) (funcall source-revision edit))
          (error "The shared section has changed since this edit."))))
    (dolist (plan plans) (check-projection (car plan) (cdr plan)))
    (dolist (plan plans)
      (let ((view (car plan)))
        (loop for (start end text) in (cdr plan)
              for point = (splice (char-index->bp view start) (char-index->bp view end) text)
              when (eq view buffer) do (setf destination point))))
    (dolist (edit edits)
      (let* ((section (section-edit-section edit))
             (text (section-string section))
             (start (section-edit-start edit)))
        (setf (slot-value section 'text)
              (concatenate 'string (subseq text 0 start) (funcall inserted edit)
                           (subseq text (+ start (length (funcall removed edit))))))
        (setf (section-revision section) (funcall revision edit))
        (note-section-changed section)))
    destination))

(defun discard-future (buffer)
  (let ((records (shiftf (future buffer) nil)))
    (dolist (record records)
      (dolist (view (change-buffers record))
        (when (member record (future view))
          (discard-future view))))))

(defun commit-change (buffer record)
  (let ((views (change-buffers record)))
    (prog1 (apply-change buffer record)
      (dolist (view views)
        (discard-future view)
        (push record (past view))))))

(defun commit-edits (buffer edits)
  (commit-change buffer (make-change :edits edits :buffers (affected-buffers edits))))

(defun edit-section (section start before after)
  (with-deuce-edit-lock
    (when (section-read-only-p section) (error "The section is read-only."))
    (if (section-nodes section)
        (commit-edits (node-buffer (first (section-nodes section)))
                      (list (make-text-edit section start before after)))
        (progn
          (setf (slot-value section 'text)
                (concatenate 'string (subseq (section-string section) 0 start) after
                             (subseq (section-string section) (+ start (length before))))
                (section-revision section) (gensym "SECTION-REVISION-"))
          (note-section-changed section)))))

(defmethod replace-interval! ((interval interval) (text string))
  (with-deuce-edit-lock
    (multiple-value-bind (a b) (bounds interval)
      (if (string= (interval-text interval) text)
          (copy-bp b :moving nil)
          (let* ((buffer (bp-buffer a)) (start (bp->char-index a)) (end (bp->char-index b)))
            (unless (buffer-nodes buffer) (add-node! buffer (make-section-node (make-empty-section))))
            (commit-edits buffer (make-section-edits buffer start end text))
            (char-index->bp buffer (+ start (length text))))))))

(defun detach-buffer-history (buffer)
  (dolist (record (append (past buffer) (future buffer)))
    (setf (change-buffers record) (remove buffer (change-buffers record))))
  (setf (past buffer) nil (future buffer) nil))

(defun replay (buffer undo)
  (with-deuce-edit-lock
    (let* ((source (if undo #'past #'future))
           (record (first (funcall source buffer))))
      (when record
        (let ((views (change-buffers record)))
          (unless (every (lambda (view) (eq record (first (funcall source view)))) views)
            (error "Undo or redo the later edit in the other buffer first."))
          (prog1 (apply-change buffer record undo)
            (dolist (view views)
              (if undo
                  (push (pop (past view)) (future view))
                  (push (pop (future view)) (past view))))))))))

(defun undo! (buffer) (replay buffer t))
(defun redo! (buffer) (replay buffer nil))
(defun undo-all! (buffer) (loop while (undo! buffer) count t))
(defun redo-all! (buffer) (loop while (redo! buffer) count t))

(defun reset-undo-history (buffer)
  (discard-future buffer)
  ;; A shared revision must remain available to every participating view.
  (unless (some (lambda (record) (rest (change-buffers record))) (past buffer))
    (setf (past buffer) nil))
  (mark-buffer-saved buffer))

(defun undo-history-state (buffer)
  (values (length (past buffer)) (length (future buffer))))
