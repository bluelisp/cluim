;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Simple mail composition and sending

(defclass mail-buffer (buffer) ())
(defvar *mail-buffer-count* 0)

(defun check-mail-header-value (value)
  (when (some (lambda (character) (find character '(#\Return #\Newline))) value)
    (error "A mail header cannot contain a newline."))
  value)

(defun make-mail-buffer (&key name (to "") (subject "") (body "") (cc "") from)
  (dolist (header (list to subject cc from)) (when header (check-mail-header-value header)))
  (let ((header (make-instance 'mail-header-section
                               ; Make the header section
                               :text (format nil "~@[From: ~A~%~]To: ~A~%Cc: ~A~%Subject: ~A"
                                             from to cc subject)))
        (divider (make-instance 'mail-divider-section :text (format nil "~%~%")))
        ; Make the body section
        (body (make-instance 'mail-body-section :text (copy-seq body))))
    ; Build the mail buffer, which consists of the header followed by the body
    (make-instance 'mail-buffer :name (or name (format nil "*Mail ~D*" (incf *mail-buffer-count*)))
                   :major-mode :mail :sections (list header divider body))))

;; Upstream used a mail-specific dirty predicate. Drafts now share revision
;; tracking and a successful send updates the saved revision.
; If there's any data in the body of the mail, claim that it's modified

;/ Parsing the contents of a mail buffer

(defstruct mail-message headers body)

(defun mail-header (message name)
  (cdr (assoc name (mail-message-headers message) :test #'string-equal)))

(defun parse-mail-buffer (buffer)
  ;--- I admit it, this is a pretty cheesy header parser
  (check-type buffer mail-buffer)
  (let* ((text (buffer-text buffer))
         (divider (find-if (lambda (node) (typep (node-section node) 'mail-divider-section))
                           (buffer-nodes buffer)))
         (separator (if divider (node-start-index divider) (search (format nil "~%~%") text)))
         (headers nil))
    (unless separator (error "Separate the mail headers and body with a blank line."))
    (dolist (line (split-lines (subseq text 0 separator)))
      (let ((colon (position #\: line)))
        (cond
          ((and (plusp (length line)) (find (char line 0) '(#\Space #\Tab)) headers)
           (setf (cdar headers) (concatenate 'string (cdar headers) " "
                                            (check-mail-header-value (string-trim '(#\Space #\Tab) line)))))
          ((and colon (plusp colon)
                (every (lambda (char) (and (< 32 (char-code char) 127) (char/= char #\:)))
                       (subseq line 0 colon)))
           (push (cons (subseq line 0 colon)
                       (check-mail-header-value
                        (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
                 headers))
          (t (error "Invalid mail header ~S." line)))))
    (make-mail-message :headers (nreverse headers) :body (subseq text (+ separator 2)))))

;/ Mail mode

(defclass mail-mode (fundamental-mode) ())
(register-major-mode :mail 'mail-mode "mail")
(defmethod mode-name ((mode mail-mode)) "Mail")

(defmethod mode-command-binding ((mode mail-mode) command-set gesture prefix)
  (or (call-next-method)
      (and (eq (command-set-name command-set) :emacs) (eq prefix :control-c)
           (cdr (assoc gesture '(((:control :s) . :send-mail)
                                 ((:control :c) . :send-and-close-mail)
                                 ((:control :w) . :mail-signature))
                       :test #'equal)))))

;/ Mail header section
(defclass mail-header-section (basic-section) ())

;/ Mail body section
(defclass mail-body-section (basic-section) ())

;/ Divider lines

; This is a subclass of <diagram-line> because it is meant to be part of the
; structure of the buffer.  If it were a subclass of <structural-diagram-line>,
; users could accidentally delete the line, which we don't want.
;; The dedicated read-only section keeps the same protection in all views.
(defclass mail-divider-section (basic-section) ())
(defmethod section-read-only-p ((section mail-divider-section)) t)

(defun mail-divider-line-p (line)
  (typep (line-section line) 'mail-divider-section))

;/ Mail sending commands

(defun send-mail-buffer (buffer transport)
  "Parse BUFFER and pass a MAIL-MESSAGE to TRANSPORT. Mark it saved on success."
  (unless transport (error "Configure a Deuce mail transport to send this draft."))
  (let* ((message (parse-mail-buffer buffer))
         (to (mail-header message "To")))
    (unless (and to (plusp (length to))) (error "Enter a recipient in the To field."))
    (multiple-value-bind (sent reason) (funcall transport message)
      (unless sent (error "Mail failed: ~A" (or reason "No reason given.")))
      (mark-buffer-saved buffer)
      message)))

;; Standalone uses one window. The send-and-close command retires the draft
;; from the session and selects a remaining buffer.
; Kill the buffer and close the window
; Or in Emacs mode, just "bury" this buffer at the bottom
;--- Too bad 'select-buffer' doesn't know how to bury it!

;---*** Insert the signature
(defun insert-mail-signature! (buffer signature)
  "Append SIGNATURE after a mail signature delimiter in the draft body."
  (check-type buffer mail-buffer)
  (check-type signature string)
  (let* ((message (parse-mail-buffer buffer))
         (body (mail-message-body message))
         (end (interval-end-bp buffer)))
    (insert! end (with-output-to-string (stream)
                   (when (and (plusp (length body))
                              (char/= #\Newline (char body (1- (length body)))))
                     (terpri stream))
                   (write-line "-- " stream)
                   (write-string signature stream)
                   (unless (and (plusp (length signature))
                                (char= #\Newline (char signature (1- (length signature)))))
                     (terpri stream))))))

; For specialization by back-ends
(defun make-sendmail-transport (program)
  "Return a transport using a sendmail-compatible executable at PROGRAM."
  (lambda (message)
    (let ((text (with-output-to-string (stream)
                  (dolist (header (mail-message-headers message))
                    (format stream "~A: ~A~%" (car header) (cdr header)))
                  (terpri stream)
                  (write-string (mail-message-body message) stream))))
      (multiple-value-bind (output diagnostic status)
          (uiop:run-program (list (namestring (pathname program)) "-t" "-oi")
                            :input (make-string-input-stream text) :output :string
                            :error-output :string :ignore-error-status t)
        (declare (ignore output))
        (values (eql status 0) diagnostic)))))
