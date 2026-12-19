;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Shell mode, for building shells and interactors

(define-protocol <<shell-mode>> <<major-mode>>
  getter (shell-section?
    section :: <section>) (=> shell-section? :: <boolean>)
  function (shell-input-complete?
    mode :: <shell-mode>
     buffer :: <basic-shell-buffer> section :: <basic-shell-section>)
 (=> complete? :: <boolean> message :: (false-or <string>))
  function (process-shell-input
    mode :: <shell-mode>
     buffer :: <basic-shell-buffer> section :: <basic-shell-section> &key window) (=>)
  function (do-process-shell-input
    mode :: <shell-mode>
     buffer :: <basic-shell-buffer> section :: <basic-shell-section> &key window) (=>)
  function (terminate-shell
    mode :: <shell-mode> buffer :: <basic-shell-buffer>) (=>))

; Intended for subclassing...
(defclass <shell-mode> (<major-mode>) () (declare (dylan-modifiers open abstract)))

(defmethod mode-name
    ((mode <shell-mode>)) (declare (dylan-results (name <byte-string>)))
  "Shell")

(defmethod initialize-major-mode
    ((mode <shell-mode>) &key (command-set (mode-command-set mode))) (declare (dylan-results))
  (next-method)
  (let ((nothing 0)))
  (let ((shift $shift-key)))
  (let ((control $control-key)))
  (let ((meta $meta-key)))
  (let ((command-set (copy-command-set command-set))))
  (setf (mode-command-set mode) command-set)
  (dylan-select command-set-name (command-set)
    :|emacs| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector #\p meta previous-shell-input)
                    (vector #\n meta next-shell-input)
                    (vector :|up| control previous-shell-input)
                    (vector :|down| control next-shell-input)
                    (vector :|return| nothing activate-shell-input-newline)
                    (vector :|return| control activate-shell-input)
                    (vector #\w control trim-shell-output-history)
                    (vector #\g control cancel-shell-command))
      (let ((command-table (escape-command-table command-set))))
      (add-commands! command-table
                    (vector #\p nothing previous-shell-input)
                    (vector #\n nothing next-shell-input))
    :|windows| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector :|up| control previous-shell-input)
                    (vector :|down| control next-shell-input)
                    (vector :|return| nothing activate-shell-input-newline)
                    (vector :|return| control activate-shell-input)
                    (vector #\x control trim-shell-output-history)
                    (vector :|escape| nothing cancel-shell-command))
    otherwise =>
      (vector)))


;/ Shell mode buffers

; Shell buffers consist of a set of (hard) sections, where each section
; represents one input/output interaction with the user
(defclass <basic-shell-buffer>
    (<basic-special-purpose-buffer>) ((dylan-slot
  ; State for 'next/previous-shell-input'
  slot %current-input :: false-or (<section-node>) = nil) (dylan-slot
  slot shell-buffer-section-class :: <class> = <simple-shell-section> ,
    :init-keyword :section-class)) (declare (dylan-modifiers open abstract)))

; Want to be able to trim the output history across sections...
(defmethod buffer-has-hard-sections?
    ((buffer <basic-shell-buffer>)) (declare (dylan-results (hard-sections? <boolean>)))
  nil)

; The idea is to initially position the point in the latest shell section
; into which the user can type some input, or at the end of the "header"
; section if there is one
(defmethod buffer-initial-point
    ((buffer <basic-shell-buffer>) &key (point (false-or <basic-bp>) nil))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (loop for node = buffer-end-node (buffer) then node-previous (node) ,
         :until ~ node do
      (let ((section (node-section node))))
      (when (shell-section? section)
        (return (line-start (section-start-line section)))))
    (let ((node (buffer-start-node buffer))))
    (let ((section (and node (node-section node)))))
    (when section
      (return (line-start (section-end-line section))))
    (next-method)))

(defmethod revert-buffer
    ((buffer <basic-shell-buffer>)
     &key (buffer-filler (false-or <function>) nil) major-mode)
 (declare (dylan-results (reverted? <boolean>)))
  (ignore buffer-filler major-mode)
  nil)

(defmethod kill-buffer
    ((buffer <basic-shell-buffer>)
     &key (frame *editor-frame*) editor no-exit-frame) (declare (dylan-results))
  (ignore frame editor no-exit-frame)
  (terminate-shell (buffer-major-mode buffer) buffer)
  (next-method))

(defclass <simple-shell-buffer> (<basic-shell-buffer>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-shell-buffer>))
(define-domain initialize sealed <simple-shell-buffer>)


;/ Shell mode sections

(defclass <basic-shell-section> (<basic-section>) ((dylan-slot
  ; The interval from the 'section-start-line' up to, but not including,
  ; 'section-output-line' is the input part of the section.  The interval
  ; from 'section-output-line' through 'section-end-line' is the output
  ; part of the section.  If 'section-output-line' is #f, then no output
  ; has occurred in the section yet.
  slot section-output-line :: false-or (<basic-line>) = nil ,
    :init-keyword :output-line)) (declare (dylan-modifiers open abstract)))

(defmethod shell-section?
    ((section <section>)) (declare (dylan-results (shell-section? <boolean>)))
  nil)

(defmethod shell-section?
    ((section <basic-shell-section>)) (declare (dylan-results (shell-section? <boolean>)))
  t)

(defclass <simple-shell-section> (<basic-shell-section>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-shell-section>))
(define-domain initialize sealed <simple-shell-section>)


;/ Shell input, for presentations

(defclass <shell-input> (<basic-interval>) () (declare (dylan-modifiers open)))

(defclass <simple-shell-input> (<shell-input>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <shell-input>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (input <simple-shell-input>)))
  (apply make <simple-shell-input> initargs))

(define-domain make sealed singleton (<simple-shell-input>))
(define-domain initialize sealed <simple-shell-input>)


;/ Shell mode methods

; Methods should return #t when the current input section is complete,
; otherwise they should return #f and (optionally) an error message
(defmethod shell-input-complete?
    ((mode <shell-mode>)
     (buffer <basic-shell-buffer>) (section <basic-shell-section>))
 (declare (dylan-results (complete? <boolean>) (message (false-or <string>))))
  (values t nil))

(defmethod process-shell-input
    ((mode <shell-mode>)
     (buffer <basic-shell-buffer>) (section <basic-shell-section>)
     &key (window (frame-window *editor-frame*))
          (processor do-process-shell-input)) (declare (dylan-results))
  ; Set up 'section-output-line', opening a line for the new output if necessary
  (let ((start-line (section-start-line section))))
  (let ((start-bp (line-start start-line))))
  (let ((end-line (section-end-line section))))
  (let ((end-bp (line-end end-line))))
  (insert-moving! end-bp #\Newline)
  (setf (section-output-line section) (bp-line end-bp))        ; first line of output
  (let ((interval (make-interval start-bp (line-end (line-previous (bp-line end-bp)))
                               :in-order? t))))
  (block
    (funcall ; Ask the concrete mode implementation to process the input
    ; This will presumably generate some output in the process
    processor mode buffer section :window window)
    ; Mark the input section with a "presentation"
    (let ((property (list :|input| interval))))
    (local (local-method set-property ((line <basic-line>) si ei last?)
            (ignore si ei last?)
            (setf (line-properties line)
              (concatenate! (line-properties line) property))))
    (do-lines set-property interval)
  (dylan-cleanup
    (create-next-shell-section buffer section :window window))))

(defmethod create-next-shell-section
    ((buffer <basic-shell-buffer>) (section <basic-section>)
     &key (window (frame-window *editor-frame*))) (declare (dylan-results))
  ; Protect this section against further modifications
  (let ((old-node (section-node section :buffer buffer))))
  (setf (interval-read-only? old-node) t)
  ; Now create the next shell section
  (let ((new-node (make-empty-section-node buffer
                              :section-class (shell-buffer-section-class buffer)))))
  (add-node! buffer new-node)
  (move-point! (interval-end-bp new-node) :window window)
  (queue-redisplay window $display-text :centering 1))

; Methods should process the input and insert the output at the
; end of the section, setting the appropriate redisplay degree
(defmethod do-process-shell-input
    ((mode <shell-mode>)
     (buffer <basic-shell-buffer>) (section <basic-shell-section>)
     &key (window (frame-window *editor-frame*))) (declare (dylan-results))
  (ignore window)
  nil)

(defmethod terminate-shell
    ((mode <shell-mode>) (buffer <basic-shell-buffer>)) (declare (dylan-results))
  nil)


;/ Shell mode commands

(define-command activate-shell-input frame
    (concatenate 'string "Activate the current shell input line.
"
    "If the current position is not in the active input section,
"
    "this will copy the section into the active input section.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
  (let ((bp (point))))
  (let ((line (bp-line bp))))
  (let ((last-node (buffer-end-node buffer))))
  (let ((section (node-section last-node))))
  (when (shell-section? section)
    (cond ((eq (line-section line) section)
      ; Try to activate the input
      (let ((mode (buffer-major-mode buffer))) (declare (dylan-type mode <shell-mode>)))
      (multiple-value-bind (complete? message) (shell-input-complete? mode buffer section))
      (cond (complete?
        (process-shell-input mode buffer section :window window)
        (setf (%current-input buffer) nil)
        (setf (frame-last-command-type frame) :|shell|))
      (t
        (cond (message
          (command-error message))
        (t
          (do-insert-newline frame)
          (setf (frame-last-command-type frame) :|insert|))))))
    (t
      (copy-previous-section frame (line-section line))))))

(define-command activate-shell-input-newline frame
    (concatenate 'string "Insert a newline, then activate the current shell input line.
"
    "If the current position is not in the active input section,
"
    "this will copy the section into the active input section.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
  (let ((bp (point))))
  (let ((line (bp-line bp))))
  (let ((last-node (buffer-end-node buffer))))
  (let ((section (node-section last-node))))
  (when (shell-section? section)
    (cond ((eq (line-section line) section)
      ; Try to activate the input iff the newline was at the end of the input,
      ; or there is only trailing whitespace
      (let ((end-bp (interval-end-bp buffer))))
      (cond ((or (equal bp end-bp)
          (equal (forward-over bp (vector #\Space #\Tab #\Newline #\Page)) end-bp))
        (funcall ; Ensure redisplay has already happened in case the input line gets
        ; a parse error
        redisplay-window window)
        (activate-shell-input frame))
      (t
        (do-insert-newline frame)
        (setf (frame-last-command-type frame) :|insert|))))
    (t
      (copy-previous-section frame (line-section line))))))

(defmethod copy-previous-section
    ((frame <editor-state-mixin>) (section <basic-section>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
  (let ((last-node (buffer-end-node buffer))))
  (let ((line (and section (section-start-line section)))))
  (let ((input (and line (get-property (line-properties line) :|input|)))))
  (when input
    (let ((interval (make-interval (interval-start-bp last-node) (interval-end-bp last-node)
                                 :in-order? t))))
    (let ((bp (interval-end-bp last-node))))
    (move-point! bp)
    (delete! interval)
    (insert-moving! bp input)
    (move-point! bp)
    (queue-redisplay window $display-text :centering 1))
  (setf (frame-last-command-type frame) :|insert|))


(define-command previous-shell-input frame
    "Yank the previous shell input line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
  (let ((last-node (buffer-end-node buffer))))
  (let ((node (or (%current-input buffer) last-node))))
  (let ((wrapped? nil)))
  (block break
    ; Loop until we find a node that's got an #"input" property,
    ; but don't wrap around more than once
    (loop while t do
      (setf node (dylan-case
                (node-previous node) =>
                  (node-previous node)
                wrapped? =>
                  (command-error "The input history is empty")
                otherwise =>
                  (setf wrapped? t)
                  (node-previous last-node)))
      (cond (node
        (setf (%current-input buffer) node)
        (let ((section (node-section node))))
        (when (shell-section? section)
          (let ((line (and section (section-start-line section)))))
          (let ((input (and line (get-property (line-properties line) :|input|)))))
          (when input
            (let ((interval (make-interval (interval-start-bp last-node) (interval-end-bp last-node)
                                         :in-order? t))))
            (let ((bp (interval-end-bp last-node))))
            (move-point! bp)
            (delete! interval)
            (insert-moving! bp input)
            (move-point! bp)
            (queue-redisplay window $display-text :centering 1)
            (break))))
      (t
        (command-error "The input history is empty")))))
  (setf (frame-last-command-type frame) :|shell|))

(define-command next-shell-input frame
    "Yank the next shell input line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
  (let ((first-node (buffer-start-node buffer))))
  (let ((last-node (buffer-end-node buffer))))
  (let ((node (or (%current-input buffer) last-node))))
  (let ((wrapped? nil)))
  (block break
    (loop while t do
      (setf node (dylan-case
                (node-next node) =>
                  (node-next node)
                wrapped? =>
                  (command-error "The input history is empty")
                otherwise =>
                  (setf wrapped? t)
                  (node-next first-node)))
      (cond (node
        (setf (%current-input buffer) node)
        (let ((section (node-section node))))
        (when (shell-section? section)
          (let ((line (and section (section-start-line section)))))
          (let ((input (and line (get-property (line-properties line) :|input|)))))
          (when input
            (let ((interval (make-interval (interval-start-bp last-node) (interval-end-bp last-node)
                                         :in-order? t))))
            (let ((bp (interval-end-bp last-node))))
            (move-point! bp)
            (delete! interval)
            (insert-moving! bp input)
            (move-point! bp)
            (queue-redisplay window $display-text :centering 1)
            (break))))
      (t
        (command-error "The input history is empty")))))
  (setf (frame-last-command-type frame) :|shell|))


(define-command trim-shell-output-history frame
    "Remove the marked sections from the shell's output history."
  (block return
    (let ((bp1 (point))))
    (let ((bp2 (mark))))
    (cond (bp2
      (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
      (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
      (multiple-value-bind (bp1 bp2) (order-bps bp1 bp2))
      (let ((start-node (bp-node bp1))))
      (let ((end-node (bp-node bp2))))
      (let ((last-node (buffer-end-node buffer))))
      ; If both BPs are in the last node, it's just a simple cut operation
      (when (and (eq start-node last-node) (eq end-node last-node))
        (return (cut-region frame)))
      ; Otherwise, "trim" the output history
      (when (eq end-node last-node)
        (setf end-node (node-previous last-node))
        (when (not end-node)
          (command-error "You can't delete the only remaining input section")))
      (move-point! (section-start-line (node-section (node-next end-node))))
      (let ((interval (make-interval (interval-start-bp start-node) (interval-end-bp end-node)
                                   :in-order? t))))
      (kill! interval)
      (queue-redisplay window $display-all))
    (t
      (command-error "There is no selected region")))))

(define-command cancel-shell-command frame
    "Cancel the current command, then start a new input section."
  (let ((reset? (eq (frame-last-command-type frame) :|cancel|))))
  (cancel-command frame)
  (when reset?
    (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
    (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-shell-buffer>)))
    (let ((last-node (buffer-end-node buffer))))
    (let ((section (node-section last-node))))
    (create-next-shell-section buffer section :window window)
    (setf (funcall ; Next control-G shouldn't cancel the input...
    frame-last-command-type frame) nil)))
