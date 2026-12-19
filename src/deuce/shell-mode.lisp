;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Shell mode, for building shells and interactors

; Intended for subclassing...
(defclass shell-mode (fundamental-mode) ())
(register-major-mode :shell 'shell-mode)
(defmethod mode-name ((mode shell-mode)) "Shell")

;/ Shell mode buffers

; Shell buffers consist of a set of (hard) sections, where each section
; represents one input/output interaction with the user
(defclass shell-buffer (buffer)
  ((directory :initarg :directory :reader shell-directory)
   (history :initform nil :reader shell-history)
   ; State for 'next/previous-shell-input'
   (history-index :initform nil :accessor shell-history-index)
   (draft :initform "" :accessor shell-draft)
   (process :initform nil :reader shell-process)
   (output :initform nil :reader shell-output)))

; Want to be able to trim the output history across sections...
; The idea is to initially position the point in the latest shell section
; into which the user can type some input, or at the end of the "header"
; section if there is one
(defun make-shell-buffer (&key (directory *default-pathname-defaults*) (name "*Shell*")
                               (mode :shell))
  (make-instance 'shell-buffer :name name :major-mode mode
                 :directory (uiop:ensure-directory-pathname directory)))

;/ Shell mode sections

; The interval from the 'section-start-line' up to, but not including,
; 'section-output-line' is the input part of the section.  The interval
; from 'section-output-line' through 'section-end-line' is the output
; part of the section.  If 'section-output-line' is #f, then no output
; has occurred in the section yet.

;/ Shell input, for presentations

(defun shell-input-interval (buffer)
  (buffer-end-node buffer))

(defun shell-input-active-p (buffer)
  (not (null (shell-process buffer))))

;/ Shell mode methods

; Methods should return #t when the current input section is complete,
; otherwise they should return #f and (optionally) an error message
(defgeneric shell-input-complete-p (mode buffer input))
(defmethod shell-input-complete-p ((mode shell-mode) (buffer shell-buffer) input)
  (declare (ignore input))
  t)

; A concrete mode can supply a different local program or argument list.
(defgeneric shell-command (mode buffer input))
(defmethod shell-command ((mode shell-mode) (buffer shell-buffer) input)
  (list "/bin/sh" "-c" input))

(defun launch-shell-process (command directory output)
  (destructuring-bind (program &rest arguments) command
    #+sbcl
    (sb-ext:run-program program arguments :directory directory :search t :input nil
                        :output output :if-output-exists :supersede :error :output :wait nil)
    #+ccl
    ;; CCL 1.11 does not take a directory argument. Pass it as a separate
    ;; argument to a shell that changes directory before executing the command.
    (ccl:run-program "/bin/sh"
                     (mapcar (lambda (value) (coerce value 'simple-string))
                             (list* "-c" "cd -- \"$1\" && shift && exec \"$@\"" "deuce"
                                    (namestring directory) program arguments))
                     :input nil :output output :if-output-exists :supersede :error :output :wait nil)
    #-(or sbcl ccl)
    (error "Shell processes are supported on SBCL and CCL.")))

(defun shell-process-running-p (process)
  #+sbcl (member (sb-ext:process-status process) '(:running :stopped))
  #+ccl (member (ccl:external-process-status process) '(:running :stopped)))

(defun stop-shell-process (process)
  #+sbcl (sb-ext:process-kill process 9)
  #+ccl (ccl:signal-external-process process 9 :error-if-exited nil))

(defun shell-process-result (process)
  #+sbcl (progn (sb-ext:process-wait process) (sb-ext:process-exit-code process))
  #+ccl (progn
          (ccl:process-wait "Deuce shell completion"
                            (lambda () (not (shell-process-running-p process))))
          (nth-value 1 (ccl:external-process-status process))))

(defun process-shell-input (buffer)
  "Submit the pending input, returning true when a local process was started."
  (when (shell-process buffer) (error "A shell command is already running."))
  (when (buffer-read-only-p buffer) (error "The shell buffer is read-only."))
  (let* ((input (interval-text (shell-input-interval buffer)))
         (mode (buffer-major-mode buffer)))
    (unless (find-if-not #'source-space-p input) (return-from process-shell-input nil))
    (multiple-value-bind (complete reason) (shell-input-complete-p mode buffer input)
      (unless complete (error "~A" (or reason "Shell input is incomplete."))))
    ;; The process writes to a staging file until its result can be appended.
    ; Set up 'section-output-line', opening a line for the new output if necessary
    ; first line of output
    (let ((output (uiop:with-temporary-file (:pathname pathname :prefix "deuce-shell-" :keep t)
                    pathname))
          (started nil))
      (unwind-protect
           (progn
             ; Ask the concrete mode implementation to process the input
             ; This will presumably generate some output in the process
             (setf (slot-value buffer 'process)
                   (launch-shell-process (shell-command mode buffer input) (shell-directory buffer) output))
             (setf (slot-value buffer 'output) output
                   (buffer-read-only-p buffer) t
                   (shell-history-index buffer) nil
                   started t))
        (unless started (uiop:delete-file-if-exists output)))
      t)))

(defun finish-shell-input (buffer &key cancel)
  "Collect a completed command's output and status, or stop it when CANCEL is true."
  (let ((process (shell-process buffer)) (file (shell-output buffer)))
    (when (and process (or cancel (not (shell-process-running-p process))))
      (unwind-protect
           (progn
             (when (and cancel (shell-process-running-p process))
               (stop-shell-process process))
             (let* ((status (shell-process-result process))
                    (output (or (ignore-errors (uiop:read-file-string file :external-format :utf-8))
                                "[Unable to decode process output]"))
                    (node (shell-input-interval buffer))
                    (input (interval-text node))
                    (end (interval-end-bp buffer)))
               (setf (buffer-read-only-p buffer) nil)
               (insert! end
                        (with-output-to-string (stream)
                          (terpri stream)
                          (write-string output stream)
                          (when (and (plusp (length output))
                                     (char/= #\Newline (char output (1- (length output)))))
                            (terpri stream))
                          (cond (cancel (write-line "[Cancelled]" stream))
                                ((not (eql status 0)) (format stream "[Exit ~A]~%" status)))))
               ; Mark the input section with a "presentation"
               (push (cons node input) (slot-value buffer 'history))
               ; Protect this section against further modifications
               ; Now create the next shell section
               (add-node! buffer (make-section-node (make-empty-section)))
               (protect-shell-transcript buffer)
               (reset-undo-history buffer)))
        (setf (slot-value buffer 'process) nil (slot-value buffer 'output) nil
              (buffer-read-only-p buffer) nil)
        (uiop:delete-file-if-exists file))
      t)))

; Methods should process the input and insert the output at the
; end of the section, setting the appropriate redisplay degree

;/ Shell mode commands

; Try to activate the input
; Try to activate the input iff the newline was at the end of the input,
; or there is only trailing whitespace
; Ensure redisplay has already happened in case the input line gets
; a parse error
(defun shell-point-ready-p (buffer point)
  "Return true when POINT is in pending input with only whitespace after it."
  (let ((input (shell-input-interval buffer)))
    (and (bp-within-interval-p point input)
         (every #'source-space-p (interval-text (make-interval point (interval-end-bp input)))))))

(defmethod mode-command-binding ((mode shell-mode) command-set gesture prefix)
  (declare (ignorable command-set))
  (or (call-next-method)
      (and (null prefix) (equal gesture '(:control :return)) :submit-buffer)))

(defun recall-shell-input (buffer direction)
  "Replace the pending input with an older or newer history entry."
  (unless (shell-input-active-p buffer)
    (let* ((index (shell-history-index buffer))
           (history (shell-history buffer))
           (next (+ (or index -1) direction)))
      (when (<= -1 next (1- (length history)))
        ; Loop until we find a node that's got an #"input" property,
        ; but don't wrap around more than once
        (unless index (setf (shell-draft buffer) (interval-text (shell-input-interval buffer))))
        (setf (shell-history-index buffer) (unless (minusp next) next))
        (replace-interval! (shell-input-interval buffer)
                           (if (minusp next) (shell-draft buffer) (cdr (nth next history))))))))


(defun protect-shell-transcript (buffer &optional (read-only t))
  (loop with limit = (bp-line (interval-start-bp (shell-input-interval buffer)))
        for line = (bp-line (interval-start-bp buffer)) then (line-next line)
        until (eq line limit)
        do (setf (line-read-only-p line) read-only)))

(defun trim-shell-output-history (buffer selection)
  "Remove the completed shell interactions touched by SELECTION.
Return the following point and the removed text. Keep the pending input."
  (with-deuce-edit-lock
    (unless (eq buffer (interval-buffer selection)) (error "The selection belongs to another buffer."))
    (when (shell-input-active-p buffer) (error "Wait for the current shell command to finish."))
    (let* ((start (interval-start-bp selection)) (end (interval-end-bp selection))
           (history (shell-history buffer))
           (entries (remove-if-not (lambda (entry)
                                     (let ((node (car entry)))
                                       (and (bp< start end) (bp< (interval-start-bp node) end)
                                            (bp< start (interval-end-bp node)))))
                                   history)))
      ; If both BPs are in the last node, it's just a simple cut operation
      ;; The pane handles the pending input when this returns NIL.
      (when entries
        ; Otherwise, "trim" the output history
        (let* ((first (caar (last entries)))
               (position (node-start-index first))
               (text (interval-text (make-interval (interval-start-bp first)
                                                    (interval-end-bp (caar entries)))))
               (sections (mapcar (lambda (entry) (node-section (car entry))) entries))
               (edits (mapcar (lambda (section)
                                (make-text-edit section 0 (section-string section) ""))
                              sections)))
          (protect-shell-transcript buffer nil)
          (unwind-protect
               (progn
                 ;; The pending input's edit records are section-relative and survive trimming.
                 (apply-change buffer (make-change :edits edits))
                 (setf (saved buffer)
                       (loop for node in (buffer-nodes buffer) for revision in (saved buffer)
                             for section = (node-section node)
                             collect (if (member section sections) (section-revision section) revision)))
                 ; Next control-G shouldn't cancel the input...
                 (setf (slot-value buffer 'history) (remove-if (lambda (entry) (member entry entries)) history)
                       (shell-history-index buffer) nil))
            (protect-shell-transcript buffer))
          (values (char-index->bp buffer position) text))))))
