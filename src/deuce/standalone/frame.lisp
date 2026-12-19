;;; Module:       standalone-deuce-internals
;;; Synopsis:     Standalone wrapper for DUIM-Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.standalone-deuce)

;/ DUIM back-end for a top-level Deuce editor

(defclass deuce-frame (editor-frame)
  ((confirming-close :initform nil :accessor confirming-close-p)
   (mail-transport :initarg :mail-transport :reader frame-mail-transport)
   (mail-signature :initarg :mail-signature :reader frame-mail-signature)
   (save-backups :initarg :save-backups :accessor frame-save-backups-p)
   (incremental-find :initform nil :accessor frame-incremental-find-p)
   (completion :initform nil :accessor frame-completion)
   (shell-timers :initform (make-hash-table) :reader frame-shell-timers)))

(defun run-editor-command (frame function)
  (let ((pane (frame-editor-pane frame)))
    (handler-case
        (execute-mode-command (buffer-major-mode (editor-buffer pane))
                              (editor-buffer pane) function frame)
      (error (condition)
        (editor-message frame (princ-to-string condition))
        nil))))

(defun make-deuce-command (function)
  (lambda (frame)
    (run-editor-command frame function)
    ;; Handled even when a dialog is cancelled.
    t))

(defun new-file (frame &key name (major-mode :fundamental))
  (let* ((editor (frame-editor frame))
         (name (or name (loop for i from 1
                             for name = (if (= i 1) "Untitled" (format nil "Untitled ~D" i))
                             unless (find-buffer editor name) return name))))
    (switch-editor-buffer frame (add-buffer editor (make-buffer :name name :major-mode major-mode)))))

(defun path-dialog (frame title &optional pathname)
  (let* ((initial (or pathname *default-pathname-defaults*))
         (answer (first (editor-prompt frame title
                                       (list (list "File path" (namestring initial)))))))
    (when (and answer (plusp (length answer))) answer)))

(defun find-file (frame)
  (let ((path (path-dialog frame "Open File" (buffer-pathname (frame-editor-buffer frame)))))
    (when path (switch-editor-buffer frame (visit-file (frame-editor frame) path)))))

(defun write-file-as (frame)
  (let* ((buffer (frame-editor-buffer frame))
         (path (path-dialog frame "Save File As" (buffer-pathname buffer))))
    (when path
      (let ((other (find-buffer-from-pathname (frame-editor frame) path)))
        (when (and other (not (eq buffer other)))
          (error "That path is already open in another buffer."))
        (when (or (eq buffer other) (not (probe-file path))
                  (confirm-editor-action frame "Replace File" "Replace the existing file?"))
          (multiple-value-bind (filename copy)
              (save-buffer-as buffer path :overwrite (not (eq buffer other)) :backup (frame-save-backups-p frame))
            (declare (ignore filename))
            (when copy
              (switch-editor-buffer frame (add-buffer (frame-editor frame) copy))))
          (refresh-editor (frame-editor-pane frame)))))))

(defun write-current-file (frame)
  (let ((buffer (frame-editor-buffer frame)))
    (cond ((buffer-pathname buffer) (save-buffer buffer :backup (frame-save-backups-p frame)))
          ((shared-buffer-source-homes buffer) (save-shared-buffer-sources buffer :backup (frame-save-backups-p frame)))
          (t (write-file-as frame)))
    (refresh-editor (frame-editor-pane frame))))

(defun write-all-files (frame &optional (buffers (editor-buffers (frame-editor frame))))
  (let* ((original (frame-editor-buffer frame))
         (buffers (remove-if-not #'buffer-modified-p buffers)))
    (unwind-protect
        (dolist (buffer buffers t)
          (when (buffer-modified-p buffer)
            (switch-editor-buffer frame buffer)
            (write-current-file frame)
            (when (buffer-modified-p buffer) (return))))
      (switch-editor-buffer frame original)
      (refresh-editor (frame-editor-pane frame)))))

(defun okay-to-discard-buffer-p (frame buffer)
  (or (not (buffer-modified-p buffer))
      (confirm-editor-action frame "Unsaved Changes"
                             (format nil "Discard changes to ~A?" (buffer-name buffer)))))

(defun save-before-close-p (frame buffers)
  (let ((modified (remove-if-not #'buffer-modified-p buffers)))
    (or (null modified)
        (case (ask-to-save-editor-buffers frame modified)
          (:save (write-all-files frame modified))
          (:discard t)))))

(defun close-file (frame)
  (let* ((editor (frame-editor frame)) (buffer (frame-editor-buffer frame)))
    (when (save-before-close-p frame (list buffer))
      (stop-frame-shell frame buffer)
      (remove-buffer editor buffer :discard t)
      (let ((next (first (editor-buffers editor))))
        (if next (switch-editor-buffer frame next) (new-file frame)))
      (forget-editor-point frame buffer))))

(defun reload-file (frame)
  (let* ((pane (frame-editor-pane frame)) (buffer (editor-buffer pane)))
    (when (and (buffer-pathname buffer) (okay-to-discard-buffer-p frame buffer))
      (revert-editor-buffer pane))))

(defvar *confirmed-editor-exit* nil)

(defmethod frame-can-exit-p ((frame deuce-frame))
  (or (eq frame *confirmed-editor-exit*)
      (and (not (confirming-close-p frame))
           (unwind-protect
                (progn
                  (setf (confirming-close-p frame) t)
                  (save-before-close-p frame (editor-buffers (frame-editor frame))))
             (setf (confirming-close-p frame) nil)))))

(defmethod exit-frame :around ((frame deuce-frame) &key destroy-p)
  (declare (ignore destroy-p))
  (when (and (frame-port frame) (frame-can-exit-p frame))
    (let ((*confirmed-editor-exit* frame))
      (call-next-method))))

(defun switch-buffer-command (frame)
  (let ((buffer (choose-editor-buffer frame)))
    (when buffer (switch-editor-buffer frame buffer))))

(defun new-scratch-buffer (frame)
  (let ((answer (first (editor-prompt frame "New Scratch Buffer" (list (list "Buffer name" ""))))))
    (when answer
      (new-file frame :name (unless (zerop (length answer)) answer) :major-mode :text))))

(defun history-command (frame redo)
  (let ((pane (frame-editor-pane frame)))
    (editor-undo pane redo)
    (refresh-editor pane)))

(defun clipboard-command (frame cut)
  (let ((pane (frame-editor-pane frame)))
    (copy-editor-selection pane :cut cut)
    (refresh-editor pane)))

(defun paste-command (frame)
  (paste-editor-clipboard (frame-editor-pane frame)))

(defun find-next-string (frame &optional reverse)
  (let* ((pane (frame-editor-pane frame)) (buffer (editor-buffer pane))
         (query (editor-search-string frame)))
    (when (and query (plusp (length query)))
      (let* ((selection (editor-selection pane))
             (start (if selection
                        (if reverse (interval-start-bp selection) (interval-end-bp selection))
                        (editor-point pane)))
             (index (bp->char-index start))
             (text (buffer-text buffer))
             (match (or (if reverse
                            (search query text :test #'char-equal :from-end t :end2 index)
                            (search query text :test #'char-equal :start2 index))
                        (and (editor-wrap-search-p pane)
                             (search query text :test #'char-equal :from-end reverse)))))
        (if match
            (progn
              (set-editor-selection pane (char-index->bp buffer match)
                                    (char-index->bp buffer (+ match (length query))))
              (refresh-editor pane))
            (editor-message frame (format nil "No match for ~S." query)))))))

(defun find-string (frame)
  (if (frame-incremental-find-p frame)
      (let ((pane (frame-editor-pane frame)))
        (perform-editor-command pane :isearch-forward)
        (refresh-editor pane))
      (let ((query (first (editor-prompt frame "Find"
                                        (list (list "Find" (or (editor-search-string frame) "")))))))
        (when (and query (plusp (length query)))
          (setf (editor-search-string frame) query)
          (find-next-string frame)))))

(defun replace-string (frame)
  (let ((answer (editor-prompt frame "Replace All"
                               (list (list "Find" (or (editor-search-string frame) ""))
                                     (list "Replace with" "")))))
    (when answer
      (destructuring-bind (query replacement) answer
        (let* ((pane (frame-editor-pane frame))
               (count (replace-all! (editor-buffer pane) query replacement)))
          (setf (editor-search-string frame) query)
          (clear-editor-selection pane)
          (refresh-editor pane)
          (editor-message frame (format nil "Replaced ~D occurrence~:P." count)))))))

(defun query-replace-string (frame)
  (let* ((pane (frame-editor-pane frame)) (buffer (editor-buffer pane))
         (answers (editor-prompt frame "Query Replace"
                                 (list (list "Find" (or (editor-search-string frame) ""))
                                       (list "Replace with" "")))))
    (when answers
      (destructuring-bind (query replacement) answers
        (when (zerop (length query)) (error "Enter text to find."))
        (setf (editor-search-string frame) query)
        (unwind-protect
             (loop with index = (bp->char-index (editor-point pane))
                   for match = (search query (buffer-text buffer) :test #'char-equal :start2 index)
                   while match
                   for end = (+ match (length query))
                   do (set-editor-selection pane (char-index->bp buffer match) (char-index->bp buffer end))
                      (refresh-editor pane)
                      (let ((choice (choose-from-dialog '(:replace :skip :all)
                                                       :owner pane :title "Replace this match?"
                                                       :width 300 :height 150
                                                       :label-key #'string-capitalize)))
                        (case choice
                          (:replace
                           (let ((point (replace-interval! (editor-selection pane) replacement)))
                             (setf index (bp->char-index point))))
                          (:skip (setf index end))
                          (:all (replace-all! buffer query replacement :start match) (return))
                          (otherwise (return)))))
          (clear-editor-selection pane)
          (refresh-editor pane))))))

(defun insert-file (frame)
  (let ((path (path-dialog frame "Insert File")))
    (when path
      (unless (probe-file path) (error 'file-error :pathname path))
      (let ((pane (frame-editor-pane frame)))
        (perform-editor-command pane :insert-text (buffer-text (open-file-buffer path)))
        (refresh-editor pane)))))

(defun prompt-editor-position (frame command unit current)
  (let* ((pane (frame-editor-pane frame))
         (answer (first (editor-prompt frame (format nil "Go to ~A" unit)
                                       (list (list (format nil "~A number" unit)
                                                   (write-to-string (1+ current))))))))
    (when answer
      (let ((number (parse-integer answer :junk-allowed nil)))
        (perform-editor-command pane command number)
        (refresh-editor pane)))))

(defun go-to-line (frame)
  (prompt-editor-position frame :go-to-line "Line"
                          (bp->line-index (editor-point (frame-editor-pane frame)))))

(defun go-to-character (frame)
  (prompt-editor-position frame :go-to-character "Character"
                          (bp->char-index (editor-point (frame-editor-pane frame)))))

(defun show-editor-key-bindings (frame)
  (let* ((pane (frame-editor-pane frame)) (set (editor-command-set pane))
         (name (format nil "~A Key Bindings" (string-capitalize (command-set-name set))))
         (text (with-output-to-string (stream)
                 (do-command-set-bindings
                  (lambda (command gesture prefix)
                    (let ((binding (or (editor-gesture-binding pane gesture prefix) command)))
                      (format stream "~@[~A ~]~{~A~^+~}~20T~A~40T~A~%"
                              prefix gesture (string-capitalize binding) (editor-command-description binding))))
                  set))))
    (show-editor-result-buffer frame name text)))

(defclass editor-result-buffer (buffer) ())

(defun show-editor-result-buffer (frame name text)
  (let* ((editor (frame-editor frame))
         (existing (find-if (lambda (buffer)
                              (and (typep buffer 'editor-result-buffer) (string= name (buffer-name buffer))))
                            (editor-buffers editor)))
         (buffer (or existing (add-buffer editor (make-instance 'editor-result-buffer
                                                                 :name name :major-mode :text)))))
    (unwind-protect
         (progn (setf (buffer-read-only-p buffer) nil)
                (replace-interval! buffer text)
                (cluim.deuce::reset-undo-history buffer))
      (setf (buffer-read-only-p buffer) t))
    (switch-editor-buffer frame buffer)))

(defun filter-editor-lines (frame)
  (let* ((pane (frame-editor-pane frame))
         (query (first (editor-prompt frame "Filter Lines" (list (list "Search text" ""))))))
    (when query
      (let ((operation (choose-from-dialog '(:matching :non-matching) :owner pane :title "Show Lines"
                                           :label-key #'string-capitalize :height 120)))
        (when operation
          (let* ((interval (or (editor-selection pane)
                               (make-interval (editor-point pane) (interval-end-bp (editor-buffer pane)))))
                 (inverse (eq operation :non-matching))
                 (name (format nil "Lines ~:[~;not ~]matching ~S" inverse query)))
            (show-editor-result-buffer frame name
                                       (format nil "~{~A~^~%~}" (matching-lines interval query :invert inverse)))))))))

(defun set-editor-mode (frame mode)
  (let ((pane (frame-editor-pane frame)))
    (when (typep (editor-buffer pane) '(or shell-buffer mail-buffer))
      (error "Switch to a text buffer to change mode."))
    (setf (buffer-major-mode (editor-buffer pane)) mode)
    (refresh-editor pane)))

(defun visit-source-definition (frame definition)
  (when definition
    (switch-editor-buffer frame (source-definition-buffer definition))
    (let ((pane (frame-editor-pane frame))
          (point (interval-start-bp (definition-interval definition))))
      (clear-editor-selection pane)
      (move-bp! (editor-point pane) (bp-line point) (bp-index point))
      (refresh-editor pane))))

(defun browse-definitions (frame)
  (visit-source-definition frame (choose-source-definition frame (editor-definitions (frame-editor frame)))))

(defun view-definition-section (frame)
  (let* ((pane (frame-editor-pane frame)) (view (make-definition-view (editor-point pane))))
    (switch-editor-buffer frame (add-buffer (frame-editor frame) view))))

(defun edit-home-definition (frame)
  (let* ((pane (frame-editor-pane frame)) (point (source-home-point (editor-point pane))))
    (unless point (error "This definition has no source file."))
    (switch-editor-buffer frame (add-buffer (frame-editor frame) (bp-buffer point)))
    (clear-editor-selection pane)
    (move-bp! (editor-point pane) (bp-line point) (bp-index point))
    (refresh-editor pane)))

(defun editor-name-interval (pane)
  (or (editor-selection pane)
      (multiple-value-bind (start end) (atom-under-bp (editor-point pane))
        (make-interval start end))))

(defun edit-source-definition (frame)
  (let* ((pane (frame-editor-pane frame))
         (name (interval-text (editor-name-interval pane)))
         (definitions (editor-definitions (frame-editor frame))))
    (flet ((matching (name)
             (remove-if-not (lambda (definition) (string-equal name (source-definition-name definition))) definitions)))
      (let ((matches (matching name)))
        (unless matches
          (let ((answer (first (editor-prompt frame "Edit Definition" (list (list "Name" name))))))
            (unless answer (return-from edit-source-definition nil))
            (setf matches (matching answer))
            (unless matches (error "No open source defines ~A." answer))))
        (visit-source-definition frame (if (rest matches) (choose-source-definition frame matches) (first matches)))))))

(defun complete-source-name (frame)
  (let* ((pane (frame-editor-pane frame)) (range (editor-name-interval pane))
         (buffer (editor-buffer pane))
         (prefix (interval-text range))
         (names (if (typep (buffer-major-mode buffer) 'xml-mode)
                    (xml-element-completions buffer prefix)
                    (remove-duplicates
                     (loop for definition in (editor-definitions (frame-editor frame))
                           for name = (source-definition-name definition)
                           when (and (typep (buffer-major-mode (source-definition-buffer definition)) 'dylan-mode)
                                     (source-name-prefix-p prefix name))
                             collect name)
                     :test #'string-equal)))
         (name (cond ((null names) (error "No source completion for ~S." prefix))
                     ((rest names) (choose-from-dialog names :owner pane :title "Complete Source Name"))
                     (t (first names)))))
    (when name
      (set-editor-selection pane (interval-start-bp range) (interval-end-bp range))
      (perform-editor-command pane :insert-text name))))

(defun show-source-signature (frame)
  (let* ((pane (frame-editor-pane frame))
         (name (interval-text (editor-name-interval pane)))
         (definitions (remove-if-not (lambda (definition)
                                       (and (source-definition-signature definition)
                                            (string-equal name (source-definition-name definition))))
                                     (editor-definitions (frame-editor frame))))
         (definition (cond ((null definitions) (error "No source signature for ~S." name))
                           ((rest definitions) (choose-source-definition frame definitions))
                           (t (first definitions)))))
    (when definition
      (let ((signature (source-definition-signature definition)))
        (setf (cluim.editor::pending-editor-feedback pane)
              (format nil "~A ~A(~{~A~^, ~})" (dylan-signature-type signature)
                      (dylan-signature-name signature) (dylan-signature-parameters signature)))))))

(defstruct source-completion buffer tick start end candidates)

(defun expand-source-atom (frame)
  (let* ((pane (frame-editor-pane frame)) (buffer (editor-buffer pane))
         (saved (frame-completion frame)) (point (bp->char-index (editor-point pane)))
         (continuing (and saved (eq buffer (source-completion-buffer saved))
                          (= (buffer-modification-tick buffer) (source-completion-tick saved))
                          (= point (source-completion-end saved)) (null (editor-selection pane))))
         (range (if continuing
                    (make-interval (char-index->bp buffer (source-completion-start saved)) (editor-point pane))
                    (editor-name-interval pane)))
         (start (bp->char-index (interval-start-bp range)))
         (prefix (interval-text range))
         (candidates (if continuing (source-completion-candidates saved)
                         (and (plusp (length prefix)) (source-atom-completions buffer prefix start)))))
    (unless candidates (error "No text expansion for ~S." prefix))
    (set-editor-selection pane (interval-start-bp range) (interval-end-bp range))
    (perform-editor-command pane :insert-text (first candidates))
    (setf (frame-completion frame)
          (make-source-completion :buffer buffer :tick (buffer-modification-tick buffer)
                                  :start start :end (bp->char-index (editor-point pane))
                                  :candidates (append (rest candidates) (list (first candidates)))))))

(defun new-shell (frame)
  (let* ((editor (frame-editor frame))
         (buffer (or (find-buffer editor "*Shell*")
                     (add-buffer editor (make-shell-buffer
                                         :directory (if (buffer-pathname (frame-editor-buffer frame))
                                                        (uiop:pathname-directory-pathname
                                                         (buffer-pathname (frame-editor-buffer frame)))
                                                        *default-pathname-defaults*))))))
    (switch-editor-buffer frame buffer)))

(defun stop-frame-shell (frame buffer)
  (let ((timers (frame-shell-timers frame)))
    (when (gethash buffer timers)
      (funcall (gethash buffer timers))
      (remhash buffer timers)))
  (when (and (typep buffer 'shell-buffer) (shell-input-active-p buffer))
    (finish-shell-input buffer :cancel t)))

(defmethod handle-event :before ((frame deuce-frame) (event frame-destroyed-event))
  (dolist (buffer (editor-buffers (frame-editor frame)))
    (stop-frame-shell frame buffer)))

(defun submit-shell-input (frame buffer)
  (when (process-shell-input buffer)
    (let ((timers (frame-shell-timers frame)))
      (labels ((poll ()
                 (remhash buffer timers)
                 (handler-case
                     (if (finish-shell-input buffer)
                         (when (eq buffer (frame-editor-buffer frame))
                           (let ((pane (frame-editor-pane frame))
                                 (end (interval-end-bp buffer)))
                             (clear-editor-selection pane)
                             (move-bp! (editor-point pane) (bp-line end) (bp-index end))
                             (refresh-editor pane)))
                         (schedule))
                   (error (condition)
                     (editor-message frame (princ-to-string condition)))))
               (schedule ()
                 (setf (gethash buffer timers)
                       (call-after-port-delay (frame-port frame) 1/20 #'poll))))
        (handler-case (schedule)
          (error (condition)
            (stop-frame-shell frame buffer)
            (error condition)))))))

(defun trim-shell-transcript (frame)
  (let ((pane (frame-editor-pane frame)))
    (perform-editor-command pane :trim-shell-transcript)
    (refresh-editor pane)))

(defun compose-mail (frame)
  (let* ((pane (frame-editor-pane frame))
         (buffer (add-buffer (frame-editor frame) (make-mail-buffer))))
    (switch-editor-buffer frame buffer)
    (let ((point (line-end (buffer-line buffer 0))))
      (move-bp! (editor-point pane) (bp-line point) (bp-index point)))
    (refresh-editor pane)))

(defun send-current-mail (frame)
  (let ((buffer (frame-editor-buffer frame)))
    (unless (typep buffer 'mail-buffer) (error "Select a mail draft first."))
    (send-mail-buffer buffer (frame-mail-transport frame))
    (editor-message frame "Mail sent")))

(defun send-and-close-mail (frame)
  (send-current-mail frame)
  (close-file frame)
  (editor-message frame "Mail sent"))

(defun insert-current-mail-signature (frame)
  (let ((buffer (frame-editor-buffer frame)))
    (unless (typep buffer 'mail-buffer) (error "Select a mail draft first."))
    (let ((signature (or (frame-mail-signature frame)
                         (first (editor-prompt frame "Mail Signature" (list (list "Signature" "")))))))
      (when signature
        (insert-mail-signature! buffer signature)
        (refresh-editor (frame-editor-pane frame))))))

(defun set-frame-bindings (frame name)
  (setf (editor-command-set (frame-editor-pane frame)) name)
  (editor-message frame (format nil "~A bindings" (string-capitalize name))))

(defun editor-setting-boolean (label value)
  (cond ((typep value 'boolean) value)
        ((string-equal value "Yes") t)
        ((string-equal value "No") nil)
        (t (error "Use Yes or No for ~A." label))))

(defun apply-editor-settings (frame bindings font-size backups
                              &optional (wrap t) incremental dividers scroll-point (clipboard t) copy-line)
  (let* ((pane (frame-editor-pane frame))
         (name (or (find bindings '(:standard :emacs :windows) :test #'string-equal)
                   (error "Use Standard, Emacs, or Windows bindings.")))
         (size (parse-integer font-size))
         (backup-p (editor-setting-boolean "file backups" backups))
         (wrap-p (editor-setting-boolean "wrapping searches" wrap))
         (incremental-p (editor-setting-boolean "incremental Find" incremental))
         (dividers-p (editor-setting-boolean "definition dividers" dividers))
         (scroll-p (editor-setting-boolean "keeping point visible when scrolling" scroll-point))
         (clipboard-p (editor-setting-boolean "using the system clipboard" clipboard))
         (copy-line-p (editor-setting-boolean "copying the current line" copy-line)))
    (check-type size (integer 1))
    (setf (editor-command-set pane) name
          (frame-save-backups-p frame) backup-p
          (editor-wrap-search-p pane) wrap-p
          (frame-incremental-find-p frame) incremental-p
          (editor-definition-dividers-p pane) dividers-p
          (editor-scroll-keeps-point-p pane) scroll-p
          (editor-use-clipboard-p pane) clipboard-p
          (editor-copy-line-p pane) copy-line-p)
    (set-default-font-size pane size)
    (refresh-editor pane)))

(defun configure-editor (frame)
  (let* ((pane (frame-editor-pane frame))
         (fields (list (list "Bindings (Standard, Emacs, Windows)"
                             (string-capitalize (command-set-name (editor-command-set pane))))
                       (list "Font size" (princ-to-string (text-style-size (editor-font pane))))
                       (list "Keep file backups" (frame-save-backups-p frame))
                       (list "Wrap searches" (editor-wrap-search-p pane))
                       (list "Use incremental Find" (frame-incremental-find-p frame))
                       (list "Show Dylan definition dividers" (editor-definition-dividers-p pane))
                       (list "Keep the cursor visible when scrolling" (editor-scroll-keeps-point-p pane))
                       (list "Use the system clipboard" (editor-use-clipboard-p pane))
                       (list "Copy the current line if there is no selection" (editor-copy-line-p pane))))
         (answers (editor-prompt frame "Configure Deuce" fields
                                 :presets '(("Standard Defaults" "Standard" "15" nil t nil nil nil t nil)
                                            ("Emacs Defaults" "Emacs" "15" nil t t t nil t nil)
                                            ("Windows Defaults" "Windows" "15" nil t nil t t t t)))))
    (when answers (apply #'apply-editor-settings frame answers))))

(defmethod perform-frame-editor-command ((frame deuce-frame) pane command)
  (let* ((buffer (editor-buffer pane))
         (action (case command
                   (:new-file #'new-file)
                   (:open-file #'find-file)
                   (:save-file #'write-current-file)
                   (:save-file-as #'write-file-as)
                   (:save-all #'write-all-files)
                   (:close-buffer #'close-file)
                   (:exit-editor #'exit-frame)
                   (:switch-buffer #'switch-buffer-command)
                   (:new-scratch-buffer #'new-scratch-buffer)
                   (:go-to-line #'go-to-line)
                   (:go-to-character #'go-to-character)
                   (:filter-lines #'filter-editor-lines)
                   (:editor-help #'show-editor-key-bindings)
                   (:configure-editor #'configure-editor)
                   (:find #'find-string)
                   (:find-next (if (editor-search-string frame) #'find-next-string #'find-string))
                   (:find-previous (if (editor-search-string frame)
                                       (lambda (frame) (find-next-string frame t)) #'find-string))
                   (:replace-all #'replace-string)
                   (:query-replace #'query-replace-string)
                   (:insert-file #'insert-file)
                   (:browse-definitions #'browse-definitions)
                   (:edit-definition #'edit-source-definition)
                   (:complete-name #'complete-source-name)
                   (:show-source-signature #'show-source-signature)
                   (:dynamic-complete-name #'expand-source-atom)
                   (:open-shell #'new-shell)
                   (:compose-mail #'compose-mail)
                   (:send-mail #'send-current-mail)
                   (:send-and-close-mail #'send-and-close-mail)
                   (:mail-signature #'insert-current-mail-signature)
                   (:submit-buffer
                    (when (typep buffer 'shell-buffer)
                      (lambda (frame) (submit-shell-input frame buffer))))
                   (:accept-buffer-line
                    (when (and (typep buffer 'shell-buffer)
                               (shell-point-ready-p buffer (editor-point pane)))
                      (lambda (frame) (submit-shell-input frame buffer))))
                   (:shell-interrupt
                    (when (typep buffer 'shell-buffer)
                      (lambda (frame) (stop-frame-shell frame buffer))))
                   ((:previous-input :next-input)
                    (when (typep buffer 'shell-buffer)
                      (lambda (frame)
                        (declare (ignore frame))
                        (let ((point (recall-shell-input buffer (if (eq command :previous-input) 1 -1))))
                          (when point
                            (clear-editor-selection pane)
                            (move-bp! (editor-point pane) (bp-line point) (bp-index point))))))))))
    (when action
      (funcall action frame)
      t)))

(defparameter *deuce-command-table*
  (let ((table (make-command-table :name 'deuce)))
    (flet ((menu (name entries)
             (let ((submenu (make-command-table :name name)))
               (setf (command-table-inherit-from table)
                     (append (command-table-inherit-from table) (list submenu)))
               (add-command-table-menu-item table (string-capitalize name) 'command-table submenu)
               (dolist (entry entries)
                 (destructuring-bind (label action &optional accelerator) entry
                   (add-command submenu (make-deuce-command action)
                                :menu label :accelerator accelerator))))))
      (menu 'file (list (list "&New" #'new-file '(:control :n))
                        (list "&Open..." #'find-file '(:control :o))
                        (list "&Save" #'write-current-file '(:control :s))
                        (list "Save &As..." #'write-file-as '(:shift :control :s))
                        (list "Save A&ll" #'write-all-files)
                        (list "&Reload from Disk..." #'reload-file)
                        (list "&Close Buffer" #'close-file '(:control :w))
                        (list "E&xit" #'exit-frame '(:control :q))))
      (menu 'edit (list (list "&Undo" (lambda (frame) (history-command frame nil)) '(:control :z))
                        (list "&Redo" (lambda (frame) (history-command frame t)) '(:control :y))
                        (list "Cu&t" (lambda (frame) (clipboard-command frame t)) '(:control :x))
                        (list "&Copy" (lambda (frame) (clipboard-command frame nil)) '(:control :c))
                        (list "&Paste" #'paste-command '(:control :v))
                        (list "&Find..." #'find-string '(:control :f))
                        (list "Find &Next" #'find-next-string '(:f3))
                        (list "Replace &All..." #'replace-string '(:control :h))
                        (list "&Query Replace..." #'query-replace-string)
                        (list "&Go to Line..." #'go-to-line '(:control :g))
                        (list "Go to Character..." #'go-to-character)
                        (list "Filter Lines..." #'filter-editor-lines)
                        (list "Sort Lines" (lambda (frame)
                                             (perform-editor-command (frame-editor-pane frame) :sort-lines)
                                             (refresh-editor (frame-editor-pane frame))))))
      (menu 'buffer (list (list "&Switch Buffer..." #'switch-buffer-command '(:control :b))
                          (list "New &Scratch Buffer..." #'new-scratch-buffer)))
      (menu 'mode (append
                   (loop for (mode label) in '((:fundamental "Fundamental")
                                               (:text "Text") (:dylan "Dylan") (:xml "XML"))
                         collect (let ((mode mode))
                                   (list label (lambda (frame) (set-editor-mode frame mode)))))
                   (list (list "&Browse Definitions..." #'browse-definitions '(:control :alt :d))
                         (list "View Definition Section" #'view-definition-section)
                         (list "Edit Home Definition" #'edit-home-definition)
                         (list "Show Source Signature" (lambda (frame)
                                                         (show-source-signature frame)
                                                         (refresh-editor (frame-editor-pane frame))))
                         (list "Update Source Sections" (lambda (frame)
                                                          (let ((pane (frame-editor-pane frame)))
                                                            (perform-editor-command pane :resection-buffer)
                                                            (refresh-editor pane))))
                         (list "Comment" (lambda (frame)
                                           (perform-editor-command (frame-editor-pane frame) :comment)
                                           (refresh-editor (frame-editor-pane frame))))
                         (list "Uncomment" (lambda (frame)
                                             (perform-editor-command (frame-editor-pane frame) :uncomment)
                                             (refresh-editor (frame-editor-pane frame))))
                         (list "Insert Closing Construct"
                               (lambda (frame)
                                 (perform-editor-command (frame-editor-pane frame) :close-construct)
                                 (refresh-editor (frame-editor-pane frame)))))))
      (menu 'commands
            (append (loop for mode in '(:standard :emacs :windows)
                          collect (let ((mode mode))
                                    (list (format nil "~A Bindings" (string-capitalize mode))
                                          (lambda (frame) (set-frame-bindings frame mode)))))
                    (loop for (label command) in '(("Start Keyboard Macro" :start-macro)
                                                  ("Finish Keyboard Macro" :finish-macro)
                                                  ("Replay Keyboard Macro" :replay-macro)
                                                  ("Incremental Search" :isearch-forward)
                                                  ("Reverse Incremental Search" :isearch-backward))
                          collect (let ((command command))
                                    (list label (lambda (frame)
                                                  (perform-editor-command (frame-editor-pane frame) command)
                                                  (refresh-editor (frame-editor-pane frame))))))))
      (menu 'help (list (list "Key Bindings" #'show-editor-key-bindings)))
      (menu 'tools (list (list "Open &Shell" #'new-shell '(:control :alt :t))
                         (list "&Compose Mail" #'compose-mail '(:control :alt :m))
                         (list "Send Mail" #'send-current-mail '(:control :alt :e))
                         (list "Send and Close Mail" #'send-and-close-mail)
                         (list "Insert Mail Signature" #'insert-current-mail-signature)
                         (list "Trim Shell Transcript" #'trim-shell-transcript)
                         (list "Configure Deuce..." #'configure-editor))))
    table))

(defun undo-editor-command (frame) (history-command frame nil))
(defun redo-editor-command (frame) (history-command frame t))

(defun make-deuce-tool-bar (frame)
  (let ((buttons (loop for (label function) in '(("Open" find-file) ("Save" write-current-file)
                                                 ("Undo" undo-editor-command) ("Redo" redo-editor-command)
                                                 ("Find" find-string))
                       collect (let ((command (make-deuce-command function)))
                                 (make-instance 'push-button :label label
                                                :activate-callback (lambda (button)
                                                                     (declare (ignore button))
                                                                     (funcall command frame)))))))
    (make-instance 'tool-bar-pane :child (make-instance 'row-layout :children buttons :spacing 4))))

(defun make-deuce-frame (&key (editor (make-editor)) buffer pathname (command-set :standard)
                              mail-transport mail-signature scroll-bars save-backups tool-bar
                              (width 720) (height 440))
  "Construct a standalone editor frame, optionally visiting PATHNAME."
  (let* ((buffer (cond (buffer (add-buffer editor buffer))
                       (pathname (visit-file editor pathname))
                       (t (or (first (editor-buffers editor))
                              (add-buffer editor (make-empty-buffer))))))
         (pane (make-instance 'editor-pane :buffer buffer :width width :height height))
         (frame (make-instance 'deuce-frame :editor editor :editor-pane pane :title "Deuce"
                                :layout (if scroll-bars (make-scrolling-editor-layout pane) pane)
                                :command-table *deuce-command-table* :mail-transport mail-transport
                                :mail-signature mail-signature :save-backups save-backups
                                :status-bar (make-instance 'status-bar-pane))))
    (when tool-bar (setf (frame-tool-bar frame) (make-deuce-tool-bar frame)))
    (setf (editor-command-set pane) command-set
          (frame-input-focus frame) pane)
    (refresh-editor pane)
    frame))
