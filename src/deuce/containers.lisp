;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Source containers

(define-protocol <<source-container>>
  getter (container-pathname
    container :: <source-container>) (=> pathname :: <pathname>)
  setter (container-pathname-setter
    pathname :: <pathname> container :: <source-container> &key editor)
 (=> pathname :: <pathname>)
  getter (container-sections
    container :: <source-container>) (=> sections :: <stretchy-sequence>)
  setter (container-sections-setter
    sections :: <stretchy-sequence> container :: <source-container>)
 (=> sections :: <stretchy-sequence>)
  getter (container-has-hard-sections?
    container :: <source-container>) (=> hard-sections? :: <boolean>)
  getter (container-modified?
    container :: <source-container>) (=> modified? :: <boolean>)
  getter (container-read-only?
    container :: <source-container>) (=> read-only? :: <boolean>)
  function (container-home-buffer
    container :: <source-container> &key editor) (=> buffer :: (false-or <buffer>))
  getter (container-buffers
    container :: <source-container>) (=> buffers :: <sequence>)
  setter (container-buffers-setter
    buffers :: <sequence> container :: <source-container> &key editor)
 (=> buffers :: <sequence>)
  getter (container-undo-history
    container :: <source-container>) (=> undo-history :: (false-or <undo-history>))
  getter (container-lock
    container :: <source-container>) (=> lock :: (false-or <recursive-lock>))
  getter (container-properties
    container :: <source-container>) (=> properties :: <sequence>)
  setter (container-properties-setter
    properties :: <sequence> container :: <source-container>) (=> properties :: <sequence>)
  function (note-container-changed
    container :: <source-container>) (=>)
  function (read-container-contents
    container :: <source-container> buffer :: <buffer>) (=>)
  function (sectionize-container
    container :: <source-container>) (=> sectionized? :: <boolean>)
  function (add-section!
    container :: <source-container> section :: <section> &key after) (=>)
  function (remove-section!
    container :: <source-container> section :: <section>) (=>))

; A source container is an object that models the primary place from
; which a set of sections came from.  A simple flat file, for example,
; is a kind of source container from which sections are derived.
(defclass <basic-source-container> (<source-container>) ((dylan-slot
  sealed slot container-pathname :: <pathname> ,
    :setter %pathname-setter ,
    :required-init-keyword :pathname) (dylan-slot
  sealed slot container-sections :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed slot container-modified? :: <boolean> = nil) (dylan-slot
  ; Backpointer to all buffers that use any sections in this container
  ; We represent this as a list because the usual length is 1
  sealed slot container-buffers :: <list> = #() ,
    :setter %buffers-setter) (dylan-slot
  sealed slot container-undo-history :: <undo-history> = make (<undo-history>) ,
    :init-keyword :undo-history) (dylan-slot
  sealed slot container-modification-date :: false-or (<date>) = nil ,
    :init-keyword :modification-date) (dylan-slot
  sealed slot container-properties :: <list> = #() ,
    :init-keyword :properties) (dylan-slot
  sealed constant slot container-lock :: false-or (<recursive-lock>) = nil ,
    :init-keyword :lock)) (declare (dylan-modifiers open abstract primary)))

(defmethod find-source-container
    ((editor <editor>) (class (subclass <source-container>)) pathname &rest initargs)
 (declare (dylan-results (container <source-container>)))
  (let ((namestring (as <string> pathname))))
  (let ((containers (editor-source-containers editor))))
  (let ((container (or (gethash containers namestring)
      (progn
          (let ((new-container (apply make class :pathname pathname initargs))))
          (setf (gethash containers namestring) new-container)
          new-container)))))
  container)

(defmethod container-home-buffer
    ((container <basic-source-container>) &key (editor (frame-editor *editor-frame*)))
 (declare (dylan-results (buffer (false-or <buffer>))))
  (let ((pathname (container-pathname container))))
  (and pathname (find-buffer-from-pathname editor pathname)))

(defmethod container-pathname-setter
    ((pathname <pathname>) (container <basic-source-container>) &key editor)
 (declare (dylan-results (pathname <pathname>)))
  (let ((old-namestring (as <string> (container-pathname container)))))
  (let ((new-namestring (as <string> pathname))))
  (setf (%pathname container) pathname)
  ; Make the editor's set of source containers be keyed by the new name
  (let ((editor (or editor (and *editor-frame* (frame-editor *editor-frame*))))))
  (when editor
    (remhash (editor-source-containers editor) old-namestring)
    (setf (gethash (editor-source-containers editor) new-namestring) container))
  pathname)

(defmethod container-buffers-setter
    ((buffers <list>) (container <basic-source-container>) &key editor)
 (declare (dylan-results (buffers <list>)))
  (setf (%buffers container) buffers)
  ; If this is the last buffer using this source container,
  ; get rid of the source container too
  (let ((editor (or editor (and *editor-frame* (frame-editor *editor-frame*))))))
  (when (and editor (empty? buffers))
    (let ((namestring (as <string> (container-pathname container)))))
    (remhash (editor-source-containers editor) namestring))
  buffers)

;--- How do we decide whether to use a database file?
(defmethod source-container-class
    ((pathname <pathname>)) (declare (dylan-results (class (subclass <source-container>))))
  <flat-file-source-container>)


(defmethod note-container-changed
    ((container <basic-source-container>)) (declare (dylan-results))
  (setf (container-modified? container) t))

(defmethod sectionize-container
    ((container <basic-source-container>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (sectionized? <boolean>)))
  ; If the container has hard sections, those sections are definitive,
  ; so don't go sectionizing it
  (unless (container-has-hard-sections? container)
    (let ((mode (find-mode-from-pathname (container-pathname container)))))
    (do-sectionize-container mode container)))

(defmethod add-section!
    ((container <basic-source-container>) (section <basic-section>)
     &key (after (type-union <basic-section> (one-of nil :|start| :|end|)) :|end|)) (declare (dylan-results))
  (assert (not (section-container section))
         "The section %= is already in the container %=" section (section-container section))
  (let ((index (dylan-select after
                nil , :|start| =>
                  :|start|
                :|end| =>
                  :|end|
                otherwise =>
                  (assert (eq (section-container after) container)
                         "The 'after' section %= is not in the container %=" after container)
                  (+ (position (container-sections container) after) 1)))))
  (setf (section-container section) container)
  (insert-at! (container-sections container) section index))

(defmethod remove-section!
    ((container <basic-source-container>) (section <basic-section>)) (declare (dylan-results))
  (assert (eq (section-container section) container)
         "The section %= is not in the container %=" section (section-container section))
  (setf (funcall ;---*** This needs to notify all the nodes using this section
  section-container section) nil)
  (setf (container-sections container) (remove! (container-sections container) section)))


;/ Flat file source containers

(defclass <flat-file-source-container> (<basic-source-container>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<flat-file-source-container>))
(define-domain initialize sealed <flat-file-source-container>)

(defmethod container-has-hard-sections?
    ((container <flat-file-source-container>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (hard-sections? (singleton nil))))
  nil)

(defmethod container-read-only?
    ((container <flat-file-source-container>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (read-only? <boolean>)))
  (let ((pathname (container-pathname container))))
  (let ((writeable? (get-file-property pathname :|writeable?| :default t))))
  (not writeable?))

; Read the contents of the file into a single-node buffer
(defmethod read-container-contents
    ((container <flat-file-source-container>) (buffer <buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((pathname (container-pathname container))))
  ; Make a section to hold all the lines of the file
  (let ((section (make <section>
                     :container container
                     :start-line nil :end-line nil))))
  (setf (container-sections container)
    (make <stretchy-vector> :size 1 :fill section))
  (unless (member? buffer (container-buffers container))
    (push! (container-buffers container) buffer))
  ; Now read the file contents into the section
  (let ((stream (and (and pathname (file-exists? pathname))
      (make <file-stream> :locator pathname :direction :|input|)))) (declare (dylan-type stream (false-or <stream>))))
  (block
    (read-buffer-contents-from-stream buffer section stream)
  (dylan-cleanup
    (when (and stream (stream-open? stream))
      (close stream))))
  (setf (funcall ; Remember the file modification date
  container-modification-date container)
    (get-file-property pathname :|modification-date| :default (current-date)))
  (setf (container-modified? container) nil))

; Read all the lines from the stream into the single provided section
(defmethod read-buffer-contents-from-stream
    ((buffer <buffer>) (section <basic-section>) (stream (false-or <stream>))) (declare (dylan-results))
  (funcall ; Fill up the section
  read-section-contents-from-stream section stream)
  ; Now make a node for the buffer that holds the single section
  (let ((node (make-section-node buffer section))))
  (setf (node-buffer node) buffer)
  (setf (section-nodes section) (list node))
  (setf (buffer-start-node buffer) node)
  (setf (buffer-end-node buffer) node))

(defmethod read-section-contents-from-stream
    ((section <basic-section>) (stream (false-or <stream>))) (declare (dylan-results))
  (let ((first-line nil)) (declare (dylan-type first-line (false-or <basic-line>))))
  (let ((last-line nil)) (declare (dylan-type last-line (false-or <basic-line>))))
  (when stream
    (block break
      (loop while t do
        (let ((contents (read-line stream :on-end-of-stream nil))))
        (cond (contents
          (let ((line (make <text-line>
                          :contents contents
                          :section section))))
          (unless first-line
            (setf first-line line))
          (setf (line-previous line) last-line)
          (when last-line
            (setf (line-next last-line) line))
          (setf last-line line))
        (t
          (break))))))
  ; Watch out for empty or non-existent files
  (unless first-line
    (setf first-line (make <text-line>
                       :contents ""
                       :section section))
    (setf last-line first-line))
  (setf (section-start-line section) first-line)
  (setf (section-end-line section) last-line))


;/ Database source containers

(defclass <database-file-source-container> (<basic-source-container>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<database-file-source-container>))
(define-domain initialize sealed <database-file-source-container>)

(defmethod container-has-hard-sections?
    ((container <database-file-source-container>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (hard-sections? (singleton t))))
  t)

(defmethod read-container-contents
    ((container <database-file-source-container>) (buffer <buffer>)) (declare (dylan-results))
  (setf (funcall ;---*** Database files have hard sections, just read them in and create nodes
  container-modified? container) nil))


(defmethod add-section!
    ((container <database-file-source-container>) (section <basic-section>)
     &key (after (type-union <basic-section> (one-of nil :|start| :|end|)) :|end|)) (declare (dylan-results))
  (funcall ;---*** What else does this need to do?
  next-method))

(defmethod remove-section!
    ((container <database-file-source-container>) (section <basic-section>)) (declare (dylan-results))
  (funcall ;---*** What else does this need to do?
  next-method))
