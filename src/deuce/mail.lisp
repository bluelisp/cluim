;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple mail composition and sending

(defclass <mail-buffer>
    (<non-file-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<mail-buffer>))
(define-domain initialize sealed <mail-buffer>)

(defparameter *mail-buffer-count* 0 (declare (dylan-type *mail-buffer-count* <integer>)))

(defun make-mail-buffer
    (&rest buffer-initargs
     &key name (editor (frame-editor *editor-frame*))
          to subject body
     &allow-other-keys)
 (declare (dylan-results (buffer <mail-buffer>)))
  (ignore editor)
  (unless name
    (inc! *mail-buffer-count*)
    (setf name (format-to-string "Mail %d" *mail-buffer-count*)))
  (with-keywords-removed (equal buffer-initargs buffer-initargs) (vector :name :to :subject :body)
    (let ((buffer (apply make <mail-buffer>
                       :name name
                       :major-mode (find-mode <mail-mode>)
                       buffer-initargs))))
    (initialize-mail-buffer buffer :to to :subject subject :body body)
    buffer))

(defmethod initialize-mail-buffer
    ((buffer <mail-buffer>) &key to subject :body body-text) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Make the header section
  (let ((header (make-empty-section :section-class <mail-header-section>))))
  (let ((to (make <text-line> :contents (format-to-string "To: %s" (or to ""))))))
  (let ((subject (make <text-line> :contents (format-to-string "Subject: %s" (or subject ""))))))
  (setf (line-section to) header)
  (setf (section-start-line header) to)
  (setf (section-end-line header) to)
  (add-line! header subject)
  ; Make the body section
  (let ((body (make-empty-section :section-class <mail-body-section>))))
  (let ((divider (make <divider-line>))))
  (let ((stream (make <string-stream> :contents (or body-text "")))))
  (read-section-contents-from-stream body stream)
  (add-line! body divider :after :|start|)
  ; Build the mail buffer, which consists of the header followed by the body
  (let ((header-node (make-section-node buffer header))))
  (let ((body-node (make-section-node buffer body))))
  (setf (node-buffer header-node) buffer)
  (setf (buffer-start-node buffer) header-node)
  (setf (buffer-end-node buffer) header-node)
  (add-node! buffer body-node))

(defmethod revert-buffer
    ((buffer <mail-buffer>)
     &key (buffer-filler (false-or <function>) nil) major-mode) (declare (dylan-modifiers sealed))
 (declare (dylan-results (reverted? <boolean>)))
  (ignore buffer-filler major-mode)
  (initialize-mail-buffer buffer)
  t)

(defmethod buffer-initial-point
    ((buffer <mail-buffer>) &key (point (false-or <basic-bp>) nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (or point (line-end (bp-line (interval-start-bp buffer)))))

(defmethod buffer-modified?
    ((buffer <mail-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (modified? <boolean>)))
  ; If there's any data in the body of the mail, claim that it's modified
  (let ((header (buffer-start-node buffer))))
  (let ((body (and header (node-next header)))))
  (let ((section (and body (node-section body)))))
  (when section
    (let ((nlines (count-lines section))))
    (let ((line (and (> nlines 1) (line-next (section-start-line section))))))
    (or (> nlines 2) (and line (> (line-length line) 0)))))


;/ Parsing the contents of a mail buffer

(defmethod parse-mail-buffer
    ((buffer <mail-buffer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (from (false-or <byte-string>))
     (to (false-or <byte-string>))
     (cc (false-or <byte-string>))
     (subject (false-or <byte-string>)) (body (false-or <byte-string>))
     (other-headers <sequence>)))
  (let ((header-node (buffer-start-node buffer))))
  (let ((body-node (and header-node (node-next header-node)))))
  (let ((header (and header-node (node-section header-node)))))
  (let ((body (and body-node (node-section body-node)))))
  (let ((from nil)) (declare (dylan-type from (false-or <byte-string>))))
  (let ((to nil)) (declare (dylan-type to (false-or <byte-string>))))
  (let ((cc nil)) (declare (dylan-type cc (false-or <byte-string>))))
  (let ((subj nil)) (declare (dylan-type subj (false-or <byte-string>))))
  (let ((body (and body (as <byte-string> body)))) (declare (dylan-type body (false-or <byte-string>))))
  (let ((other-headers (make <stretchy-vector>))) (declare (dylan-type other-headers <stretchy-object-vector>)))
  ;--- I admit it, this is a pretty cheesy header parser
  (when header
    (local (local-method looking-at? ((contents <byte-string>) (length <integer>)
                              (string <byte-string>))
            (let ((_start 0)))
            (let ((_end (min (size string) length))))
            (string-equal? contents string :start1 _start :end1 _end)))
    (loop for line = section-start-line (header) then line-next (line) ,
         :until ~ line do
      (let ((contents (line-contents line))))
      (let ((length (line-length line))))
      (dylan-case
        (looking-at? contents length "From:") =>
          (setf from (trim-whitespace (copy-sequence contents :start 5)))
        (looking-at? contents length "To:") =>
          (setf to (trim-whitespace (copy-sequence contents :start 3)))
        (looking-at? contents length "cc:") =>
          (setf cc (trim-whitespace (copy-sequence contents :start 3)))
        (looking-at? contents length "Subject:") =>
          (setf subj (trim-whitespace (copy-sequence contents :start 8)))
        otherwise =>
          (let ((colon (position contents #\:))))
          (when colon
            (let ((name (copy-sequence contents :end colon))))
            (let ((key (as <symbol> name))))
            (let ((value (trim-whitespace (copy-sequence contents :start (+ colon 1))))))
            (add! other-headers (vector key name value))))))
  (values from to cc subj body other-headers))


;/ Mail mode

(defclass <mail-mode> (<fundamental-mode>) () (declare (dylan-modifiers sealed)))

(defmethod initialize-major-mode
    ((mode <mail-mode>) &key (command-set (mode-command-set mode))) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((control $control-key)))
  (let ((command-set (copy-command-set command-set))))
  (setf (mode-command-set mode) command-set)
  (dylan-select command-set-name (command-set)
    :|emacs| =>
      (let ((command-table (control-c-command-table command-set))))
      (add-commands! command-table
                    (vector #\s control mail-send)
                    (vector #\c control mail-send-and-exit)
                    (vector #\w control mail-signature))
    :|windows| =>
      nil
    otherwise =>
      (vector)))

(defmethod mode-name
    ((mode <mail-mode>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (name <byte-string>)))
  "Mail")

(progn
  (setf (gethash *keyword->major-mode* :|mail|) <mail-mode>)
  (setf (gethash *file-type->major-mode* :|mail|) <mail-mode>))


;/ Mail header section

(defclass <mail-header-section> (<basic-section>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<mail-header-section>))
(define-domain initialize sealed <mail-header-section>)


;/ Mail body section

(defclass <mail-body-section> (<basic-section>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<mail-body-section>))
(define-domain initialize sealed <mail-body-section>)


;/ Divider lines

; This is a subclass of <diagram-line> because it is meant to be part of the
; structure of the buffer.  If it were a subclass of <structural-diagram-line>,
; users could accidentally delete the line, which we don't want.
(defclass <divider-line> (<diagram-line>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<divider-line>))
(define-domain initialize sealed <divider-line>)

(defmethod initialize ((line <divider-line>) &key)
  (next-method)
  (setf (line-read-only? line) t))

(defmethod do-characters
    ((function <function>) (line <divider-line>)
     &key :start _start :end _end from-end? skip-test) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore _start _end from-end? skip-test)
  nil)

(defmethod dump-line
    ((line <divider-line>) (stream <stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (write-line stream "--text follows this line--"))

(defparameter $divider-line-color (make-color 150 150 150))

(defmethod display-line
    ((line <divider-line>) (mode <major-mode>) (window <basic-window>)
     (x <integer>) (y <integer>)
     &key :start (_start <integer> 0) :end _end (align-y :|top|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore _start _end)
  (multiple-value-bind (width height) (window-viewport-size window))
  (ignore height)
  (multiple-value-bind (fw height baseline fd) (font-metrics window (window-default-font window)))
  (ignore fw fd)
  (when (eq align-y :|baseline|)
    (dec! y baseline))
  (let ((offset 5)))
  (let ((line-y (+ y (floor/ height 2)))))
  (draw-line window
            (+ x offset) line-y (- (+ x width) offset) line-y
            :thickness 1 :color $divider-line-color))

(defmethod line-size
    ((line <divider-line>) (mode <major-mode>) (window <basic-window>)
     &key :start _start :end _end) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (ignore _start _end)
  (multiple-value-bind (width height) (window-viewport-size window))
  (ignore height)
  (multiple-value-bind (fw height baseline fd) (font-metrics window (window-default-font window)))
  (ignore fw fd)
  (values width height baseline))

(defmethod line-for-display-only?
    ((line <divider-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (display-only? <boolean>)))
  t)


;/ Mail sending commands

(define-command send-mail frame , &key to , subject , body
    "Compose and send a mail message."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (make-mail-buffer :to to :subject subject :body body))) (declare (dylan-type buffer <mail-buffer>)))
  (select-buffer-in-appropriate-window window buffer)
  (setf (frame-last-command-type frame) :|mail|))

(define-command mail-send frame
    "Send the current mail message."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (when (instance? buffer <mail-buffer>)
    (multiple-value-bind (from to cc subject body other-headers) (parse-mail-buffer buffer))
    (multiple-value-bind (success? message) (do-send-mail window to subject body
                     :from from :cc cc :other-headers other-headers))
    (cond (success?
      (display-message window "Mail sent"))
    (t
      (warning-dialog window "Mail failed:
%s" (or message "No reason given"))
      (command-error "Mail failed"))))
  (setf (frame-last-command-type frame) :|mail|))

(define-command mail-send-and-exit frame
    "Send the current mail message and close the mail buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (when (instance? buffer <mail-buffer>)
    (mail-send frame)
    (cond ((fixed-frame-buffer? (editor-policy (frame-editor frame)))
      (funcall ; Kill the buffer and close the window
      kill-buffer buffer))
    (t
      ; Or in Emacs mode, just "bury" this buffer at the bottom
      ;--- Too bad 'select-buffer' doesn't know how to bury it!
      (let ((prev-buffer (previously-selected-buffer window 1))))
      (when prev-buffer
        (select-buffer-in-appropriate-window window prev-buffer)))))
  (setf (frame-last-command-type frame) :|mail|))

(define-command mail-signature frame
    "Insert a signature."
  (setf (funcall ;---*** Insert the signature
  frame-last-command-type frame) :|mail|))


; For specialization by back-ends
(defgeneric do-send-mail
    ((window <window>) (to <string>) (subject <string>) (body <string>)
     &key (from (false-or <string>)) (cc (false-or <string>)) other-headers) (declare (dylan-modifiers open)))
 (=> success? :: <boolean> message :: (false-or <string>))

(defmethod do-send-mail
    ((window <window>) (to <string>) (subject <string>) (body <string>)
     &key (from (false-or <string>)) (cc (false-or <string>)) other-headers)
 (declare (dylan-results (success? <boolean>) (message (false-or <string>))))
  (values nil "Don't know how to send mail!"))
