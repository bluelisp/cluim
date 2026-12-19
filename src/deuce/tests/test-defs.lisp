;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; -=- Auxiliary classes and related methods -=-

; Editor and frame classes.

(defclass <testing-editor> (<basic-editor>) () (declare (dylan-modifiers sealed)))

(defclass <testing-frame> (<basic-editor-frame>) ())

; Window class and some dummy functions, mostly used by commands.dylan.

(defclass <testing-window> (<basic-window>) ((dylan-slot
  constant slot command-enabled?-table :: <table> = make (<table>))))

(defmethod display-buffer-name
    ((window <testing-window>) (buffer (false-or <buffer>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  ; Do nothing.
)

(defmethod command-enabled?
    ((window <testing-window>) (command <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (element (command-enabled?-table window) command :default t))

(defmethod command-enabled?-setter
    ((enabled? <boolean>) (window <testing-window>) (command <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (setf (aref (command-enabled?-table window) command) enabled?))



(defparameter *testing-editor* nil (declare (dylan-type *testing-editor* (false-or <editor>))))

(defun run-testing-deuce (&key reset?)
  (when (values ~* (or testing-editor* reset?))
    (setf *testing-editor* (make <testing-editor>)))
  (when (values ~* (or editor-frame* reset?))
    (let ((frame (make <testing-frame> :editor *testing-editor*))))
    (setf (frame-window frame) (make <testing-window> :frame frame))
    (setf ;---*** Globally set these because CAPI back-end never calls 'frame-top-level'
    *editor-frame* frame)
    (let ((buffer (make-empty-buffer <non-file-buffer>))))
    (setf *buffer* buffer)))

(run-testing-deuce :reset? t)


; Modes.

(defclass <testing-mode> (<fundamental-mode>) () (declare (dylan-modifiers sealed)))

#| We need to do this to test sectionization, but we can't because
// these mapping tables aren't exported :-(
begin
  gethash(*keyword->major-mode*,   #"testing") := <testing-mode>;
  gethash(*file-type->major-mode*, #"testing") := <testing-mode>
end;
|#

(defparameter *testing-mode-line* nil)

(defmethod do-note-line-changed
    ((mode <testing-mode>) (line <basic-line>))
 (declare (dylan-results (line <basic-line>)))
  (setf *testing-mode-line* line))

(defparameter *did-resectionize* nil (declare (dylan-type *did-resectionize* <boolean>)))

#| We're defining a method on a class we don't own here: <text-mode>.
// Ideally it'd be defined on <testing-mode> but we can't associate
// any file type with <testing-mode>, as mentioned above, so
// resectionize-section would never get here.
|#
(defmethod do-resectionize-section
    ((mode <fundamental-mode>) (section <basic-section>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (resectionized? <boolean>)))
  (setf *did-resectionize* t))


; Buffers.

(defclass <testing-special-purpose-buffer>
    (<basic-special-purpose-buffer>) () (declare (dylan-modifiers sealed)))


; Diagram lines.

(defclass <testing-diagram-line>
    (<diagram-line>) () (declare (dylan-modifiers sealed)))

(defclass <testing-structural-diagram-line>
    (<structural-diagram-line>) () (declare (dylan-modifiers sealed)))



; -=- Data structures for testing -=-

; lines, sections, nodes, container and buffer
(defparameter () *line1-1* , *line1-2* , *line1-3* , *line2-1* , *line3-1* (equal )
  (values nil nil nil nil nil))
(defparameter () *section1* , *section2* , *section3* (equal )
  (values nil nil nil))
(defparameter () *node1* , *node2* , *node3* (equal )
  (values nil nil nil))
; define variable *testing-buffer* = #f;
(defparameter *container* nil)
(defparameter *testing-buffer* nil)

; BPs
(defparameter
    () *start1-1-bp* , *middle1-1-bp* , *end1-1-bp* ,
     *start1-2-bp* , *middle1-3-bp* , *end1-3-bp* ,
     *start2-1-bp* , *middle3-1-bp* , *end3-1-bp* (equal )
  (values nil nil nil nil nil nil nil nil nil))

; intervals
(defparameter
   () *empty-interval* , *eol-interval* , *line-interval* ,
    *part-lines-interval* , *section-interval* ,
    *part-sections-interval* , *buffer-interval* (equal )
  (values nil nil nil nil nil nil nil))

(defun reset-testing-buffer-state () (declare (dylan-results))
  ; Create the buffer, and its container.
  (when *testing-buffer*
    (kill-buffer *testing-buffer*))
  (setf *container*
    (make <flat-file-source-container> :pathname "********.text"))
       (setf ; We don't try to read from this pathname!
  *testing-buffer*
    (make
         <file-buffer>
          :major-mode (find-mode <testing-mode>)
          :container *container*
          :name "*testing*"))
  (push! (container-buffers *container*) *testing-buffer*)

  (local
    (local-method make-testing-node
        ((section <section>) (start-line <line>) (end-line <line>))
     (declare (dylan-results (node <section-node>)))
      (let ((node (make <section-node> :section section
               :start-bp
                 (make <bp> :line start-line :index 0
                      :buffer *testing-buffer*)
               :end-bp
                 (make <bp> :line end-line :index (line-length end-line)
                      :buffer *testing-buffer* :moving? t)))) (declare (dylan-type node <section-node>)))
      (setf (section-nodes section) (list node))
      node))

  (setf ; ... 1st node & section, 3 lines
  *line1-1* (make <text-line> :contents (copy-sequence "Line 1")))
  (setf *line1-2* (make <text-line> :contents (copy-sequence "Line 2")))
  (setf *line1-3* (make <text-line> :contents (copy-sequence "Line 3")))
  (setf *section1* (make <section> :start-line nil :end-line nil))
  (add-line! *section1* *line1-1*)
  (add-line! *section1* *line1-2*)
  (add-line! *section1* *line1-3*)
  (setf *node1* (make-testing-node *section1* *line1-1* *line1-3*))

  (setf ; ... 2nd node & section, 1 line
  *line2-1* (make <text-line> :contents (copy-sequence "Line 4")))
  (setf *section2* (make <section> :start-line nil :end-line nil))
  (add-line! *section2* *line2-1*)
  (setf *node2* (make-testing-node *section2* *line2-1* *line2-1*))

  (setf ; ... 3rd node & section, 1 line
  *line3-1* (make <text-line> :contents (copy-sequence "Line 5")))
  (setf *section3* (make <section> :start-line nil :end-line nil))
  (add-line! *section3* *line3-1*)
  (setf *node3* (make-testing-node *section3* *line3-1* *line3-1*))

  (funcall ; ... put the sections into the container
  add-section! *container* *section1*)
  (add-section! *container* *section2*)
  (add-section! *container* *section3*)

  (funcall ; ... put the nodes into the buffer
  add-node! *testing-buffer* *node1*)
  (add-node! *testing-buffer* *node2*)
  (add-node! *testing-buffer* *node3*)

  (setf ; ... some BPs
  *start1-1-bp* (line-start *line1-1*))
  (setf *middle1-1-bp* (make-bp *line1-1* 1))
  (setf *end1-1-bp* (line-end *line1-1*))
  (setf *start1-2-bp* (line-start *line1-2*))
  (setf *middle1-3-bp* (make-bp *line1-3* 2))
  (setf *end1-3-bp* (line-end *line1-3*))
  (setf *start2-1-bp* (line-start *line2-1*))
  (setf *middle3-1-bp* (make-bp *line3-1* 3))
  (setf *end3-1-bp* (line-end *line3-1*))

  ; ... some intervals
  (dynamic-bind (equal *buffer* *testing-buffer*)
    (setf ; We need the dynamic-bind, or buffer-bp will be wrong, and so
    ; order-bps, called within make on <interval>, will get the
    ; wrong answer (but not fail).
    *empty-interval* (make-interval *start1-1-bp* *start1-1-bp*))
    (setf *eol-interval* (make-interval *end1-1-bp* *start1-2-bp*))
    (setf *line-interval* (make-interval *start1-1-bp* *end1-1-bp*))
    (setf *part-lines-interval* (make-interval *middle1-1-bp* *middle1-3-bp*))
    (setf *section-interval* (make-interval *start1-1-bp* *end1-3-bp*))
    (setf *part-sections-interval* (make-interval *middle1-3-bp* *middle3-1-bp*))
    (setf *buffer-interval* (make-interval *start1-1-bp* *end3-1-bp*))))

(progn
  (reset-testing-buffer-state))

; -=- Dynamic access to these module variables -=-

; The values of these change with each call to
; reset-testing-buffer-state, so we have to evaluate them dynamically
; to get the right value.

(defun testing-lines () (declare (dylan-results (lines <vector>) #|of: <line>|#))
  (vector *line1-1* *line1-2* *line1-3* *line2-1* *line3-1*))

(defun testing-intervals
    () (declare (dylan-results (intervals <vector>) #|of: <interval>|#))
  (vector
    *empty-interval* *eol-interval* *line-interval*
     *part-lines-interval* *section-interval* *part-sections-interval*
     *buffer-interval*))



; -=- Common test functions -=-

(defun last-line-from
    ((line <line>)
     &key (in-buffer? <boolean> nil) (verbose? <boolean> nil))
 (declare (dylan-results (last-line (false-or <line>))))
  ; Follow the line-next chain from line, until we hit #f,
  ; returning the last line we saw.  Also check that
  ; previous(next(line)) == line (when next(line) ~== #f), i.e. that
  ; next and previous pointers match up.
  (multiple-value-bind (next previous) (cond (in-buffer?
        (values (rcurry line-next-in-buffer *buffer*)
               (rcurry line-previous-in-buffer *buffer*)))
      (t
        (values line-next line-previous))))
  (block return
    (loop for this = line then next (this) , :until ~ next (this) do
      (when verbose?
        (test-output "this = %=" this))
      (unless (eq (previous (next this)) this)
        (when verbose?
          (test-output "this.next = %=, this.next.previous = %="
                      (next this) (previous (next this))))
        (return nil))
    finally this)))

; TODO(cgay): These should probably use assert-* instead of just
; logging debug output.
(defun check-buffer-bps
    ((buffer <basic-buffer>) &key (verbose? <boolean> nil))
 (declare (dylan-results (okay? <boolean>)))
  (block return
    ; Check that the node-{start,end}-bps are indeed at the start/end
    ; of lines which have no line-{previous,next}.
    (loop for node = buffer-start-node (buffer)
           then node-next (node) ,
         :until ~ node do
      (when verbose?
        (test-output "node: %=" node))
      (let ((start-bp (interval-start-bp node))))
      (let ((start-line (bp-line start-bp))))
      (let ((start-index (bp-index start-bp))))
      (let ((end-bp (interval-end-bp node))))
      (let ((end-line (bp-line end-bp))))
      (let ((end-index (bp-index end-bp))))
      (unless
          (and (and (and (and (and (and (and (not (line-previous start-line)) (eq start-index 0))
          (not (line-next end-line))) (eq end-index (line-length end-line)))
          (not (moving-bp? start-bp))) (moving-bp? end-bp))
          (not (simple-bp? start-bp))) (not (simple-bp? end-bp)))
        (when verbose?
          (or (not (line-previous start-line))
            (test-output "start line has a previous line
"))
          (or (eq start-index 0)
            (test-output "start index not == 0
"))
          (or (not (line-next end-line))
            (test-output "end line has a next line
"))
          (or (eq end-index (line-length end-line))
            (test-output
                "end index %= not == line length %=" end-index
                 (line-length end-line)))
          (or (not (moving-bp? start-bp))
            (test-output "start BP is a <moving-bp>
"))
          (or (moving-bp? end-bp)
            (test-output "end BP is not a <moving-bp>
"))
          (or (not (simple-bp? start-bp))
            (test-output "start BP is not a <permanent-bp>
"))
          (or (not (simple-bp? end-bp))
            (test-output "end BP is not a <permanent-bp>
")))
        (return nil)))

    (funcall ; Check that all line-bps are moving-bps, that they're on the
    ; right line and that their indices are in range for the line
    ; they're on.
    do-lines
      (lambda (line si ei last?)
         (ignore si ei last?)
         (loop for bp in line-bps (line) do
           (let ((_line (bp-line bp))))
           (let ((_index (bp-index bp))))
           (unless (and (and (and (moving-bp? bp) (eq _line line))
                     (<= 0 _index)) (<= _index (line-length line)))
             (when verbose?
               (or (moving-bp? bp)
                 (test-output "line BP is not a <moving-bp>
"))
               (or (eq _line line)
                 (test-output "line BP is on wrong line
"))
               (or (<= 0 _index)
                 (test-output "line BP has index < 0
"))
               (or (<= _index (line-length line))
                 (test-output "line BP has index > line length
")))
             (return nil)))) buffer)

    ; If we got this far, everything's okay.
    t))
