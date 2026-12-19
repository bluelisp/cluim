;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

(defmethod initialize-instance :after ((buffer buffer) &key (text "") (major-mode :fundamental)
                                       sections)
  (with-deuce-edit-lock
    (check-type text string)
    (let* ((container (buffer-source-container buffer))
           (sections (or sections (and container (container-sections container))
                         (list (make-section :text text)))))
      (check-section-list sections)
      (when (and container (not (equal sections (container-sections container))))
        (error "A file buffer must contain all its source container's sections in order."))
      (let ((nodes (mapcar #'make-section-node sections)))
        (install-buffer-nodes buffer nodes)
        (install-lines buffer
                       (map 'vector (lambda (s) (make-text-line :owner buffer :contents s))
                            (split-lines (format nil "~{~A~}" (mapcar #'section-string sections))))
                       0)
        (let ((first (buffer-line buffer 0)) (last (buffer-line buffer (1- (count-lines buffer)))))
          (setf (slot-value buffer 'start) (make-bp first 0 :buffer buffer)
                (slot-value buffer 'end) (make-bp last (line-length last) :buffer buffer :moving t)))
        (mark-buffer-saved buffer)
        (dolist (node nodes) (push node (section-nodes (node-section node))))
        (handler-case (setf (buffer-major-mode buffer) major-mode)
          (error (condition)
            (detach-buffer-history buffer)
            (dolist (node nodes)
              (let ((section (node-section node)))
                (setf (section-nodes section) (remove node (section-nodes section)))))
            (error condition)))
        (when (and container (not (container-home-buffer container)))
          (setf (container-home-buffer container) buffer))))))

(defun make-buffer (&key (text "") (name "Untitled") read-only (major-mode :fundamental)
                         sections container)
  (make-instance 'buffer :text text :name name :read-only read-only :major-mode major-mode
                 :sections sections :container container))

(defun make-empty-buffer () (make-buffer))
(defun buffer-text (buffer) (interval-text buffer))

(defun buffer-start-node (buffer) (first (buffer-nodes buffer)))
(defun buffer-end-node (buffer) (car (last (buffer-nodes buffer))))

(defun install-buffer-nodes (buffer nodes)
  (setf (slot-value buffer 'nodes) nodes)
  (loop with previous = nil for (node . rest) on nodes
        do (setf (node-buffer node) buffer (node-previous node) previous
                 (node-next node) (first rest) previous node)))

(defun update-buffer-nodes (buffer nodes)
  (dolist (node (set-difference (buffer-nodes buffer) nodes))
    (let ((section (node-section node)))
      (setf (section-nodes section) (remove node (section-nodes section))
            (node-buffer node) nil (node-next node) nil (node-previous node) nil)))
  (install-buffer-nodes buffer nodes)
  (dolist (node nodes)
    (pushnew node (section-nodes (node-section node)))))

(defun buffer-contains-section-p (buffer section)
  (not (null (section-node section buffer))))

(defun check-editable-buffer-structure (buffer)
  (when (or (buffer-read-only-p buffer) (buffer-source-container buffer))
    (error "Cannot change the section layout of ~A." (buffer-name buffer))))

(defun add-node! (buffer node &key (after :end))
  (with-deuce-edit-lock
    (check-editable-buffer-structure buffer)
    (let* ((section (node-section node))
           (before (case after
                     ((nil :start) (buffer-start-node buffer))
                     (:end nil)
                     (otherwise
                      (unless (eq buffer (node-buffer after)) (error "Foreign buffer node."))
                      (node-next after))))
           (offset (if before (node-start-index before)
                       (bp->char-index (interval-end-bp buffer))))
           (point (char-index->bp buffer offset))
           (nodes (loop for existing in (buffer-nodes buffer)
                        when (eq before existing) collect node
                        collect existing)))
      (when (or (node-buffer node) (buffer-contains-section-p buffer section))
        (error "Section already has a node in this buffer, or node is attached."))
      (check-projection buffer (list (list offset offset (section-string section))))
      (splice point point (section-string section))
      (detach-buffer-history buffer)
      (install-buffer-nodes buffer (if before nodes (append nodes (list node))))
      (push node (section-nodes section))
      node)))

(defun remove-node! (buffer node)
  (with-deuce-edit-lock
    (check-editable-buffer-structure buffer)
    (unless (eq (node-buffer node) buffer) (error "Foreign buffer node."))
    (let* ((section (node-section node))
           (start (node-start-index node))
           (end (+ start (length (section-string section)))))
      (check-projection buffer (list (list start end "")))
      (splice (char-index->bp buffer start) (char-index->bp buffer end) "")
      (detach-buffer-history buffer)
      (install-buffer-nodes buffer (remove node (buffer-nodes buffer)))
      (setf (section-nodes section) (remove node (section-nodes section))
            (node-buffer node) nil (node-next node) nil (node-previous node) nil)
      node)))

(defun bp-node (point)
  "Return the buffer's section node at POINT, including its final boundary."
  (let ((index (bp->char-index point)))
    (loop for (node . rest) on (buffer-nodes (bp-buffer point))
          for size = (length (section-string (node-section node)))
          for limit = size then (+ limit size)
          when (or (null rest) (< index limit)) return node)))

(defun line-node (line)
  (when (line-number line) (bp-node (line-start line))))

(defmethod line-section :around ((line basic-line))
  (let ((node (line-node line)))
    (if node (node-section node) (call-next-method))))

;/ Line navigation within buffers

(defun project-point-into-buffer (point buffer)
  "Return the corresponding point in BUFFER if it shares POINT's section."
  (if (eq (bp-buffer point) buffer)
      (copy-bp point :moving nil)
      (let* ((source (bp-node point))
             (target (when source (section-node (node-section source) buffer))))
        (when target
          (char-index->bp buffer (+ (node-start-index target) (- (bp->char-index point) (node-start-index source))))))))

(defun adjacent-line-in-buffer (line buffer step skip-test)
  ; If a skip-test is supplied, any lines satisfying that test are skipped.
  (let ((start (if buffer (project-point-into-buffer (line-start line) buffer) nil)))
    (unless (and buffer (null start))
      (loop for other = (funcall step (if start (bp-line start) line)) then (funcall step other)
            while other
            unless (and skip-test (funcall skip-test other)) return other))))

(defun line-next-in-buffer (line buffer &key (skip-test #'line-for-display-only-p))
  (adjacent-line-in-buffer line buffer #'line-next skip-test))

(defun line-previous-in-buffer (line buffer &key (skip-test #'line-for-display-only-p))
  (adjacent-line-in-buffer line buffer #'line-previous skip-test))

; Returns #t iff line1 is before line2 in the buffer
(defun line-less-p (buffer first second)
  (let ((a (project-point-into-buffer (line-start first) buffer))
        (b (project-point-into-buffer (line-start second) buffer)))
    (and a b (bp< a b))))

(defun section-less-p (buffer first second)
  (let ((a (section-node first buffer)) (b (section-node second buffer)))
    (and a b (loop for node = (node-next a) then (node-next node) while node thereis (eq node b)))))

;/ File buffers

(define-condition file-buffer-conflict (file-error) ()
  (:report (lambda (condition stream)
             (format stream "~A changed on disk. Reload it or save to another path."
                     (file-error-pathname condition)))))

(defun buffer-file-pathname (pathname)
  (let ((absolute (merge-pathnames pathname)))
    (when (or (wild-pathname-p absolute) (uiop:directory-pathname-p absolute))
      (error "Expected a file pathname, got ~A." pathname))
    (or (probe-file absolute)
        (let ((directory (uiop:pathname-directory-pathname absolute)))
          (merge-pathnames (make-pathname :name (pathname-name absolute)
                                          :type (pathname-type absolute))
                           (truename directory))))))

(defun read-buffer-file (pathname)
  (with-open-file (stream pathname :external-format :utf-8 :if-does-not-exist nil)
    (when stream
      (with-output-to-string (text)
        (loop for character = (read-char stream nil)
              while character do (write-char character text))))))

(defun decode-buffer-file (contents)
  (let ((newlines (count #\Newline contents)))
    (if (and (plusp newlines)
             (= newlines (loop for i from 1 below (length contents)
                               count (and (char= (char contents i) #\Newline)
                                          (char= (char contents (1- i)) #\Return)))))
        (values (with-output-to-string (text)
                  (loop for i below (length contents)
                        for character = (char contents i)
                        unless (and (char= character #\Return)
                                    (< (1+ i) (length contents))
                                    (char= (char contents (1+ i)) #\Newline))
                          do (write-char character text)))
                :crlf)
        (values contents :lf))))

(defun encode-buffer-file (text newline-style)
  (if (eq newline-style :crlf)
      (with-output-to-string (contents)
        (loop for character across text
              when (char= character #\Newline) do (write-char #\Return contents)
              do (write-char character contents)))
      text))

(defun write-buffer-file (pathname contents previous &key (keep-target-permissions t))
  #-linux (declare (ignore keep-target-permissions))
  (uiop:with-temporary-file (:stream stream :pathname temporary
                            :directory (uiop:pathname-directory-pathname pathname)
                            :prefix ".deuce-" :external-format :utf-8)
    #+linux
    (uiop:run-program (list "chmod" "600" (namestring temporary)))
    (write-string contents stream)
    :close-stream
    (unless (equal previous (read-buffer-file pathname))
      (error 'file-buffer-conflict :pathname pathname))
    #+linux
    (when (and previous keep-target-permissions)
      (uiop:run-program (list "chmod" (concatenate 'string "--reference=" (namestring pathname))
                              (namestring temporary))))
    (uiop:rename-file-overwriting-target temporary pathname)))

(defun buffer-pathname (buffer)
  (let ((container (buffer-source-container buffer)))
    (when container (container-pathname container))))

;---*** Locators should provide a portable way to generate backup pathnames
(defun backup-file-pathname (pathname)
  (pathname (concatenate 'string (namestring pathname) "~")))

(defun open-file-buffer (pathname &key read-only)
  "Visit UTF-8 PATHNAME. A missing file starts with an empty buffer."
  (let* ((path (buffer-file-pathname pathname))
         (contents (read-buffer-file path)))
    (multiple-value-bind (text newline-style) (decode-buffer-file (or contents ""))
      (let ((mode (find-mode-from-pathname path)))
        (make-buffer :name (file-namestring path) :read-only read-only
                     :container (make-source-container (source-text-sections mode text)
                                                       :pathname path :file-contents contents
                                                       :newline-style newline-style)
                     :major-mode mode)))))

(defun save-buffer (buffer &key (pathname (buffer-pathname buffer)) overwrite backup)
  "Save BUFFER to PATHNAME. OVERWRITE allows replacing a target. BACKUP saves its prior contents."
  (with-deuce-edit-lock
    (unless pathname (error "Choose a file name for ~A." (buffer-name buffer)))
    (when (buffer-read-only-p buffer)
      (error "Buffer ~A is read-only." (buffer-name buffer)))
    (let* ((path (buffer-file-pathname pathname))
           (container (buffer-source-container buffer))
           (same-file (equal path (buffer-pathname buffer)))
           (contents (read-buffer-file path))
           (text (encode-buffer-file (buffer-text buffer)
                                     (if container (container-newline-style container) :lf)))
           (sections (mapcar #'node-section (buffer-nodes buffer))))
      (when (and (null container) (some #'section-container sections))
        (error "Save the original file buffer for this view."))
      (if same-file
          (unless (equal contents (container-file-contents container))
            (error 'file-buffer-conflict :pathname path))
          (when (and contents (not overwrite))
            (error 'file-buffer-conflict :pathname path)))
      (when (and backup contents)
        (let ((backup-name (backup-file-pathname path)))
          (write-buffer-file backup-name contents (read-buffer-file backup-name) :keep-target-permissions nil)))
      (write-buffer-file path text contents)
      (unless sections
        ;; A composite with its last node removed still saves as an empty file.
        (let* ((section (make-empty-section)) (node (make-section-node section)))
          (install-buffer-nodes buffer (list node))
          (push node (section-nodes section))
          (setf sections (list section))))
      (unless container
        (setf container (make-source-container sections)
              (container-home-buffer container) buffer
              (slot-value buffer 'container) container))
      (setf (container-pathname container) path
            (container-file-contents container) text)
      (dolist (view (container-buffers container))
        (when (eq container (buffer-source-container view))
          (setf (buffer-name view) (file-namestring path))
          (mark-buffer-saved view)))
      (unless same-file
        (let ((mode (find-mode-from-pathname path)))
          (dolist (view (container-buffers container))
            (when (eq container (buffer-source-container view))
              (setf (buffer-major-mode view) mode)))))
      path)))

(defun save-buffer-as (buffer pathname &key overwrite backup)
  "Save BUFFER under PATHNAME. For a shared view, also return its new independent file buffer."
  (with-deuce-edit-lock
    (let ((homes (shared-buffer-source-homes buffer)))
      (if homes
          (progn
            (when (find (buffer-file-pathname pathname) homes :key #'buffer-pathname :test #'equal)
              (error "Choose a new file for the copy of this shared view."))
            (let* ((mode (find-mode-from-pathname (pathname pathname)))
                   (copy (make-buffer :major-mode mode :sections (source-text-sections mode (buffer-text buffer))))
                   (path (save-buffer copy :pathname pathname :overwrite overwrite :backup backup)))
              (values path copy)))
          (save-buffer buffer :pathname pathname :overwrite overwrite :backup backup)))))

;/ Resectioning file buffers

(defstruct section-placement section text revision start end)
(defstruct (section-layout-change (:include change)) container before after projections keep-view-sections)

(defun section-layout (sections &optional (identities sections))
  (loop for parsed in sections for section in identities
        for text = (section-string parsed)
        for start = 0 then end
        for end = (+ start (length text))
        collect (make-section-placement :section section :text text :start start :end end
                                         :revision (if (string= text (section-string section))
                                                       (section-revision section)
                                                       (gensym "SECTION-REVISION-")))))

(defun placement-overlaps-p (left right)
  (and (< (section-placement-start left) (section-placement-end right))
       (< (section-placement-start right) (section-placement-end left))))

(defun section-layout-key (section)
  (list (class-of section) (section-definition-signature section)))

(defun reuse-source-sections (old new keys)
  ;; A split keeps the original section with its definition. A renamed or
  ;; anonymous section can still be reused where the parsed ranges overlap.
  (let ((used nil) (matches (make-hash-table :test #'eq)))
    (labels ((match-part (part test)
               (loop for item in old for key in keys
                     when (and (not (member item used)) (funcall test part item key))
                       do (push item used)
                          (setf (gethash part matches) (section-placement-section item))
                          (return))))
      (dolist (part new)
        (let ((key (section-layout-key (section-placement-section part))))
          (match-part part (lambda (part item prior-key)
                             (and (equalp key prior-key) (placement-overlaps-p part item))))))
      (loop for part in new
            for parsed = (section-placement-section part)
            unless (gethash part matches)
              do (match-part part
                             (lambda (part item key)
                               (declare (ignore key))
                               (and (eq (class-of parsed) (class-of (section-placement-section item)))
                                    (= (section-placement-start part) (section-placement-start item)))))
            collect (gethash part matches parsed)))))

(defun layout-view-nodes (nodes before after keep-sections)
  (let ((seen nil))
    (or (loop for node in nodes for section = (node-section node)
              for source = (find section before :key #'section-placement-section)
              for retained = (and keep-sections (find section after :key #'section-placement-section))
              for destinations = (when source
                                   (if retained (list retained)
                                       (remove-if-not (lambda (target)
                                                        (or (eq section (section-placement-section target))
                                                            (placement-overlaps-p source target)))
                                                      after)))
              append (loop for target in (if source (mapcar #'section-placement-section destinations) (list section))
                           unless (member target seen)
                             collect (or (find target nodes :key #'node-section) (make-section-node target))
                           and do (push target seen)))
        (list (make-section-node (make-empty-section))))))

(defun layout-view-spans (nodes layout)
  (loop for node in nodes for section = (node-section node)
        for part = (find section layout :key #'section-placement-section)
        for text = (if part (section-placement-text part) (section-string section))
        for start = 0 then end
        for end = (+ start (length text))
        collect (list (if part :source section) (if part (section-placement-start part) 0) start end text)))

(defun translate-layout-offset (offset before after)
  (let* ((span (or (find-if (lambda (span) (< offset (fourth span))) before) (car (last before))))
         (source (+ (second span) (- offset (third span)))))
    (loop for (key base start end) in after
          for limit = (+ base (- end start))
          when (and (eq key (first span)) (<= base source limit))
            return (+ start (- source base))
          finally (return (min offset (fourth (car (last after))))))))

(defun replace-layout-projection (buffer old-spans new-spans text)
  (unless (string= text (buffer-text buffer))
    (let ((old-lines (lines buffer))
          (points nil)
          (protected nil))
      (loop for line across old-lines for base = 0 then (+ base (line-length previous) 1)
            for previous = line
            do (dolist (point (line-bps line))
                 (push (cons point (translate-layout-offset (+ base (bp-index point)) old-spans new-spans))
                       points))
               (when (line-read-only-p line)
                 (push (translate-layout-offset base old-spans new-spans) protected)))
      (install-lines buffer
                     (map 'vector (lambda (contents) (make-text-line :owner buffer :contents contents))
                          (split-lines text))
                     0)
      (relocate (interval-start-bp buffer) (buffer-line buffer 0) 0)
      (dolist (entry points)
        (let ((target (if (eq (car entry) (interval-end-bp buffer))
                          (char-index->bp buffer (length text))
                          (char-index->bp buffer (cdr entry)))))
          (relocate (car entry) (bp-line target) (bp-index target))))
      (dolist (offset protected)
        (setf (line-read-only-p (bp-line (char-index->bp buffer offset))) t))
      (loop for line across old-lines
            do (setf (line-number line) nil (line-next line) nil (line-previous line) nil))
      (setf (slot-value buffer 'tick) (incf *tick*)))))

(defmethod apply-change ((buffer buffer) (record section-layout-change) &optional undo)
  (when (buffer-read-only-p buffer)
    (error "Buffer ~A is read-only." (buffer-name buffer)))
  (let* ((container (section-layout-change-container record))
         (before (if undo (section-layout-change-after record) (section-layout-change-before record)))
         (after (if undo (section-layout-change-before record) (section-layout-change-after record)))
         (old (mapcar #'section-placement-section before))
         (new (mapcar #'section-placement-section after))
         (projections (section-layout-change-projections record)))
    (unless (and (equal old (container-sections container))
                 (every (lambda (part)
                          (eq (section-placement-revision part)
                              (section-revision (section-placement-section part)))) before)
                 (every (lambda (section)
                          (or (member section old)
                              (and (not (section-container section)) (not (section-nodes section)))))
                        new))
      (error "The source layout has changed since this edit."))
    (let ((plans
            (loop for view in (union (container-buffers container) (change-buffers record))
                  for nodes = (buffer-nodes view)
                  for saved = (gethash view projections)
                  for new-nodes = (cond ((equal nodes (if undo (cdr saved) (car saved)))
                                         (if undo (car saved) (cdr saved)))
                                        ((eq container (buffer-source-container view))
                                         (loop for section in new
                                               collect (or (find section nodes :key #'node-section)
                                                           (make-section-node section))))
                                        (t (layout-view-nodes nodes before after
                                                              (section-layout-change-keep-view-sections record))))
                  for old-spans = (layout-view-spans nodes before)
                  for new-spans = (layout-view-spans new-nodes after)
                  collect (list view nodes new-nodes old-spans new-spans
                                (not (buffer-modified-p view))))))
      (dolist (plan plans)
        (destructuring-bind (view nodes new-nodes old-spans new-spans clean) plan
          (declare (ignore clean))
          (replace-layout-projection view old-spans new-spans
                                     (format nil "~{~A~}" (mapcar #'fifth new-spans)))
          (update-buffer-nodes view new-nodes)
          (setf (gethash view projections) (if undo (cons new-nodes nodes) (cons nodes new-nodes)))))
      (dolist (section (set-difference old new))
        (setf (section-container section) nil))
      (dolist (part after)
        (let ((section (section-placement-section part)))
          (setf (section-container section) container)
          (unless (eq (section-revision section) (section-placement-revision part))
            (setf (slot-value section 'text) (section-placement-text part)
                  (section-revision section) (section-placement-revision part))
            (note-section-changed section))))
      (setf (slot-value container 'sections) new)
      (dolist (plan plans)
        (when (sixth plan)
          (mark-buffer-saved (first plan)))))
    t))

(defun resection-buffer (buffer)
  "Reparse the source sections of a file buffer as an undoable layout change."
  (with-deuce-edit-lock
    (unless (buffer-source-container buffer)
      (error "Select a file buffer to update source sections."))
    (install-source-layout buffer (source-text-sections (buffer-major-mode buffer) (buffer-text buffer)))))

(defun install-source-layout (buffer parsed &optional keys)
  (let* ((container (buffer-source-container buffer))
         (sections (container-sections container)))
    (unless (and (= (length sections) (length parsed))
                 (every (lambda (old new)
                          (and (eq (class-of old) (class-of new))
                               (string= (section-string old) (section-string new))))
                        sections parsed))
      (let* ((before (section-layout sections))
             (after (section-layout parsed (reuse-source-sections before (section-layout parsed)
                                                                 (or keys (mapcar #'section-layout-key sections))))))
        (commit-change buffer (make-section-layout-change
                               :container container :before before :after after
                               :buffers (container-buffers container)
                               :keep-view-sections (not (null keys))
                               :projections (make-hash-table :test #'eq)))))))

(defun reload-section-texts (keys parsed)
  ;; Match definitions in source order. Assign unmatched text between those
  ;; anchors to the old sections in that gap, then let the sectionizer split it.
  (let* ((texts (map 'vector #'section-string parsed))
         (new-keys (map 'vector #'section-layout-key parsed))
         (replacements (make-array (length keys) :initial-element ""))
         (old-start 0) (new-start 0))
    (labels ((assign-gap (old-end new-end)
               (loop for old-index from old-start below old-end
                     while (< new-start new-end)
                     do (setf (aref replacements old-index) (aref texts new-start))
                        (incf new-start))
               (when (< new-start new-end)
                 (let ((text (format nil "~{~A~}" (coerce (subseq texts new-start new-end) 'list))))
                   (if (zerop old-end)
                       (setf (aref replacements 0) text)
                       (let ((index (1- old-end)))
                         (setf (aref replacements index)
                               (concatenate 'string (aref replacements index) text))))))
               (setf new-start new-end)))
      (loop for key in keys for index from 0
            for match = (position key new-keys :start new-start :test #'equalp)
            when match do (assign-gap index match)
                          (setf (aref replacements index)
                                (concatenate 'string (aref replacements index) (aref texts match))
                                old-start (1+ index)
                                new-start (1+ match)))
      (assign-gap (length keys) (length texts)))
    replacements))

(defun reload-section-edit (section before after)
  (let* ((start (mismatch before after))
         (suffix (loop for i downfrom (1- (length before)) to start
                       for j downfrom (1- (length after)) to start
                       while (char= (char before i) (char after j))
                       count t)))
    (make-text-edit section start (subseq before start (- (length before) suffix))
                    (subseq after start (- (length after) suffix)))))

(defun reload-buffer-sections (buffer text)
  (let* ((sections (container-sections (buffer-source-container buffer)))
         (parsed (source-text-sections (buffer-major-mode buffer) text))
         (keys (mapcar #'section-layout-key sections))
         (replacements (reload-section-texts keys parsed))
         (edits (loop for section in sections for after across replacements
                      for before = (section-string section)
                      unless (string= before after) collect (reload-section-edit section before after))))
    (when edits (commit-edits buffer edits))
    (install-source-layout buffer parsed keys)))

(defun revert-buffer (buffer)
  "Read the visited file again. Retain undo records shared by other views."
  (with-deuce-edit-lock
    (let* ((path (or (buffer-pathname buffer)
                     (error "Buffer ~A has no file." (buffer-name buffer))))
           (container (buffer-source-container buffer))
           (contents (or (read-buffer-file path) (error 'file-error :pathname path))))
      (multiple-value-bind (text newline-style) (decode-buffer-file contents)
        (let ((read-only (buffer-read-only-p buffer)))
          (unwind-protect
               (progn
                 (setf (buffer-read-only-p buffer) nil)
                 (reload-buffer-sections buffer text))
            (setf (buffer-read-only-p buffer) read-only)))
        (setf (container-newline-style container) newline-style
              (container-file-contents container) contents)
        (dolist (view (container-buffers container))
          (when (eq container (buffer-source-container view))
            (reset-undo-history view))))
      buffer)))
