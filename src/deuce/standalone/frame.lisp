;;; Module:       standalone-deuce-internals
;;; Synopsis:     Standalone wrapper for DUIM-Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM back-end for a top-level Deuce editor

(defclass <deuce-editor> (<basic-editor>) () (declare (dylan-modifiers sealed)))


;/ Random test commands

(defclass <random-sections-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Random sections of %s")) (declare (dylan-modifiers sealed)))

(defun edit-random-sections ((frame <editor-state-mixin>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))) (declare (dylan-type mode <major-mode>)))
  (let ((node-class (cond ((instance? mode <dylan-mode>) <dylan-definition-node>)
                   (t <definition-node>)))))
  (local (local-method random-sections (buffer) (declare (dylan-results (sections <vector>)))
          (let ((sections (make <stretchy-vector>))) (declare (dylan-type sections <stretchy-object-vector>)))
          (loop for i :: <integer> from 0 ,
               node = buffer-start-node (buffer) then node-next (node) ,
               :until ~ node do
            (when (even? i)
              (add! sections (node-section node))))
          sections))
  (let ((buffer (make-empty-buffer <random-sections-buffer>
                                 :definition buffer
                                 :name-key buffer-name
                                 :generator random-sections
                                 :major-mode mode
                                 :node-class node-class))))
  (revert-buffer buffer)
  (select-buffer-in-appropriate-window window buffer)
  (setf (frame-last-command-type frame) :|file|))


#| ---*** The mail sending hack...
/// Glue to simple SMTP client

define variable *smtp-mail-host* :: <string> = "mailhost";

define sideways method do-send-mail
    (window :: <basic-window>,
     to :: <string>, subject :: <string>, body :: <string>,
     #key from :: false-or(<string>), cc :: false-or(<string>), other-headers)
 => (success? :: <boolean>, message :: false-or(<string>))
  start-sockets();
  let from
    = from
      | begin
          let name = login-name();
          let host = local-host-name();
          name & host & concatenate-as(<string>, name, "@", host)
        end;
  let success? :: <boolean> = #t;
  let message  :: false-or(<string>) = #f;
  block ()
    with-smtp-message-stream (stream to *smtp-mail-host*,
                              from: from,
                              recipients: vector(to))
      // Write the other headers
      when (cc)
        write(stream, format-to-string("cc: %s\r\n", cc))
      end;
      write(stream, format-to-string("Subject: %s\r\n", subject));
      for (header in other-headers)
        let key   = header[0];
        let name  = header[1];
        let value = header[2];
        write(stream, format-to-string("%s: %s\r\n", name, value))
      end;
      write(stream, "\r\n");
      // Write the message body
      let line-start :: <integer> = 0;
      for (i :: <integer> from 0 below size(body))
        let c = body[i];
        when (c == '\n')
          write(stream, body, start: line-start, end: i);
          write(stream, "\r\n");
          line-start := i + 1;
        end;
      finally
        unless (i = line-start)
          write(stream, "\r\n")
        end;
      end
    end;
  exception (c :: <smtp-error>)
    success? := #f;
    message  := smtp-error-response(c)
  end;
  values(success?, message)
end method do-send-mail;
|#


/// DUIM command tables for Deuce

(defun make-deuce-command
    ((function <function>)) (declare (dylan-results (command <function>)))
  (let ((command (lambda (frame)
                  ; Prefer the Deuce frame to the DUIM frame...
                  (let ((frame (or *editor-frame* frame))))
                  (execute-command-in-frame frame function)))))
  command)


(define-command-table *deuce-file-comtab*
  menu-item (equal "New..." (make-deuce-command new-file))
  menu-item (equal "Open..." (make-deuce-command find-file))
  menu-item (equal "Close" (make-deuce-command close-file))
  separator
  menu-item (equal "Print..." (make-deuce-command print-file))
  separator
  menu-item (equal "Save" (make-deuce-command save-file))
  menu-item (equal "Save As..." (make-deuce-command save-file-as))
  menu-item (equal "Save All" (make-deuce-command save-all-files))
  separator
  menu-item (equal "Compile" (make-deuce-command compile-file))
  menu-item (equal "Load" (make-deuce-command load-file))
  separator
  menu-item (equal "Exit" exit-frame))

(define-command-table *deuce-edit-comtab*
  menu-item (equal "Undo" (make-deuce-command deuce/undo-command))
  menu-item (equal "Redo" (make-deuce-command deuce/redo-command))
  separator
  menu-item (equal "Cut" (make-deuce-command cut-region))
  menu-item (equal "Copy" (make-deuce-command copy-region))
  menu-item (equal "Paste" (make-deuce-command paste))
  menu-item (equal "Delete" (make-deuce-command delete-region))
  separator
  menu-item (equal "Find..." (make-deuce-command find-string))
  menu-item (equal "Find Next" (make-deuce-command find-next-string))
  menu-item (equal "Replace..." (make-deuce-command replace-string))
  separator
  menu-item (equal "Find Definition..." (make-deuce-command edit-definition))
  menu-item (equal "Random Sections" (make-deuce-command edit-random-sections)))

(define-command-table *deuce-view-comtab*
  menu-item (equal "Configure..." (make-deuce-command choose-configuration)))

(define-command-table *deuce-region-comtab*
  menu-item (equal "Evaluate" (make-deuce-command evaluate-region))
  menu-item (equal "Macroexpand" (make-deuce-command macroexpand-region))
  separator
  menu-item (equal "Browse" (make-deuce-command browse-object))
  menu-item (equal "Browse Class" (make-deuce-command browse-class))
  separator
  menu-item (equal "Arglist" (make-deuce-command show-arglist))
  menu-item (equal "Documentation" (make-deuce-command show-documentation))
  separator
  menu-item (equal "Upcase" (make-deuce-command upcase-region))
  menu-item (equal "Downcase" (make-deuce-command downcase-region))
  menu-item (equal "Indent" (make-deuce-command indent-region)))

(define-command-table *deuce-buffer-comtab*
  menu-item (equal "Evaluate" (make-deuce-command evaluate-buffer))
  separator
  menu-item (equal "Sectionize" (make-deuce-command sectionize-file))
  menu-item (equal "Revert" (make-deuce-command revert-file))
  menu-item (equal "Kill" (make-deuce-command close-file))
  separator
  menu-item (equal "Buffers..." (make-deuce-command choose-buffer)))

(define-command-table *deuce-help-comtab*
  menu-item (equal "Key Bindings" (make-deuce-command editor-key-bindings)))

(define-command-table *deuce-command-table*
  menu-item (equal "File" *deuce-file-comtab*)
  menu-item (equal "Edit" *deuce-edit-comtab*)
  menu-item (equal "View" *deuce-view-comtab*)
  menu-item (equal "Region" *deuce-region-comtab*)
  menu-item (equal "Buffer" *deuce-buffer-comtab*)
  menu-item (equal "Help" *deuce-help-comtab*))


;/ Toolbar icons

(defparameter $undo-bitmap "Undo")
(defparameter $redo-bitmap "Redo")
(defparameter $cut-bitmap "X")
(defparameter $copy-bitmap "C")
(defparameter $paste-bitmap "P")
(defparameter $find-bitmap "Find")
(defparameter $replace-bitmap "Replace")
(defparameter $find-next-bitmap ">")
(defparameter $find-previous-bitmap "<")
(defparameter $new-bitmap "New")
(defparameter $open-bitmap "Open")
(defparameter $save-bitmap "Save")


;/ DUIM back-end for a top-level Deuce editor frame

(defparameter $deuce-small-icon nil)
(defparameter $deuce-large-icon nil)

(define-frame <deuce-frame>
    <basic-editor-frame> , <simple-frame>
  constant slot %lines :: (equal (false-or <integer>) nil) ,
    :init-keyword :lines
  constant slot %columns :: (equal (false-or <integer>) nil) ,
    :init-keyword :columns
  pane (%window frame)
    (make <deuce-pane>
         :frame frame
         :lines (%lines frame)
         :columns (%columns frame))
  (layout frame)
    (scrolling :scroll-bars :|both|
      (%window frame))
  (status-bar frame)
     (make-deuce-status-bar frame)
  (command-table frame)
     *deuce-command-table*
  keyword (equal :icon $deuce-small-icon))

(defmethod initialize
    ((frame <deuce-frame>) &key) (declare (dylan-results))
  (next-method)
  (setf (frame-input-focus frame) (%window frame))
  (setf (frame-window frame) (%window frame)))

(defmethod frame-top-level
    ((frame <deuce-frame>)) (declare (dylan-results &rest values))
  (dynamic-bind (equal *editor-frame* frame)
    (let ((buffer (make-initial-buffer))))
    (dynamic-bind (equal *buffer* buffer)
      (select-buffer (frame-window frame) buffer)
      (let ((top-sheet (top-level-sheet frame))))
      (loop while t do
        (let ((event (read-event top-sheet))))
        (block
          (handle-event (event-handler (event-client event)) event)
        (dylan-exception e :: <command-error>
          (when (command-error-format-string e)
            (apply deuce/display-error-message
                  (command-error-window e)
                  (command-error-format-string e) (command-error-format-arguments e)))
          nil))))))

(defmethod handle-event
    ((frame <deuce-frame>) (event <frame-created-event>)) (declare (dylan-results))
  (next-method)
  ; Set up thread variables and initial buffer
  (let ((window (frame-window frame))) (declare (dylan-type window (false-or <basic-window>))))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer (false-or <basic-buffer>))))
  (setf *editor-frame* frame)
  (setf *buffer* buffer)
  (let ((policy (editor-policy (frame-editor frame)))))
  (window-note-policy-changed (frame-window frame) policy nil)
  (unless (and window (eq buffer (window-buffer window)))
    (select-buffer window buffer)
    (queue-redisplay window $display-all)
    (redisplay-window window)))

(defmethod exit-editor ((frame <deuce-frame>)) (declare (dylan-results))
  (exit-frame frame))

(defmethod handle-event
    ((frame <deuce-frame>) (event <frame-exit-event>)) (declare (dylan-results))
  (block return
    (let ((window (frame-window frame))) (declare (dylan-type window (false-or <basic-window>))))
    (when window
      (let ((buffers (save-buffers-dialog window :exit-label "&Close"))))
      (dylan-select buffers
        nil => nil
        :|cancel| => (return)
        otherwise =>
          (do-save-all-files frame buffers (curry deuce/display-message window))))
    (when (event-destroy-frame? event)
      ; If this frame is going away, stop tracking it
      (let ((frames (editor-frames (frame-editor frame)))))
      (remove! frames frame))
    (next-method)))

(defmethod handle-event
    ((frame <deuce-frame>) (event <frame-focus-in-event>)) (declare (dylan-results))
  (setf (frame-input-focus frame) (%window frame)))
