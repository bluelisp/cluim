;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Composite buffers

(defun shared-buffer-source-homes (buffer)
  "Return the owning file buffers for an independent view of shared source sections."
  (unless (buffer-source-container buffer)
    (remove-duplicates
     (remove nil (mapcar (lambda (node) (section-home-buffer (node-section node))) (buffer-nodes buffer))))))

(defun save-shared-buffer-sources (buffer &key backup)
  "Save each source file represented in BUFFER and mark the shared view saved."
  (with-deuce-edit-lock
    (let ((homes (shared-buffer-source-homes buffer)))
      (unless (and homes (every (lambda (node) (section-home-buffer (node-section node))) (buffer-nodes buffer)))
        (error "Every section in ~A needs a source file before saving the view." (buffer-name buffer)))
      (let ((paths (mapcar (lambda (home)
                             (if (buffer-modified-p home) (save-buffer home :backup backup) (buffer-pathname home)))
                           homes)))
        (mark-buffer-saved buffer)
        paths))))

(defun source-home-point (point)
  "Find POINT's position in the file that owns its section."
  (let* ((node (bp-node point))
         (section (when node (node-section node)))
         (home (when section (section-home-buffer section))))
    (when home (project-point-into-buffer point home))))

(defun make-definition-view (point)
  "Create an editable buffer sharing the definition section at POINT."
  (let ((node (bp-node point)))
    (unless (and (typep node 'definition-node) (node-definition-name node))
      (error "Select a definition in a sectioned source file."))
    (make-buffer :name (node-definition-name node) :major-mode (buffer-major-mode (bp-buffer point))
                 :sections (list (node-section node)))))

;/ Special-purpose buffers for browsing

(defclass definition-browsing-buffer (buffer)
  ((definition :initarg :definition :reader browsing-buffer-definition)
   (generator :initarg :generator :reader browsing-buffer-generator)))

(defun generated-definition-sections (definition generator)
  (or (coerce (funcall generator definition) 'list) (list (make-empty-section))))

(defun make-definition-browsing-buffer (definition generator &key (name-key #'princ-to-string) (mode :fundamental))
  "Make a view over the source sections returned by GENERATOR for DEFINITION."
  (with-deuce-edit-lock
    (make-instance 'definition-browsing-buffer :definition definition :generator generator
                   :name (funcall name-key definition) :major-mode mode
                   :sections (generated-definition-sections definition generator))))

(defun refresh-definition-browsing-buffer (buffer)
  "Run the view's generator again and preserve positions in retained source sections."
  (with-deuce-edit-lock
    (let ((sections (generated-definition-sections (browsing-buffer-definition buffer)
                                                    (browsing-buffer-generator buffer)))
          (nodes (buffer-nodes buffer)))
      (check-section-list sections)
      (unless (equal sections (mapcar #'node-section nodes))
        (let* ((new (loop for section in sections
                          collect (or (find section nodes :key #'node-section) (make-section-node section))))
               (spans (layout-view-spans new nil)))
          (replace-layout-projection buffer (layout-view-spans nodes nil) spans
                                     (format nil "~{~A~}" (mapcar #'fifth spans)))
          (detach-buffer-history buffer)
          (update-buffer-nodes buffer new)))
      (mark-buffer-saved buffer))))

;/ Definition browsing

(defstruct source-definition name type buffer start end signature)

(defgeneric definition-interval (object))

(defmethod definition-interval ((definition source-definition))
  (let ((buffer (source-definition-buffer definition)))
    (make-interval (char-index->bp buffer (source-definition-start definition))
                   (char-index->bp buffer (source-definition-end definition)))))

(defmethod definition-interval ((node definition-node))
  (make-interval (interval-start-bp node) (interval-end-bp node)))

(defgeneric buffer-definitions (mode buffer))
(defmethod buffer-definitions ((mode major-mode) (buffer buffer)) nil)

(defmethod buffer-definitions ((mode xml-mode) (buffer buffer))
  (loop for token in (parse-source buffer)
        when (and (null (syntax-token-parent token))
                  (member (syntax-token-kind token) '(:open :atom))
                  (syntax-token-key token))
          collect (make-source-definition :name (syntax-token-key token) :type "element" :buffer buffer
                                          :start (syntax-token-start token)
                                          :end (syntax-token-end (or (syntax-token-mate token) token)))))

(defmethod buffer-definitions ((mode dylan-mode) (buffer buffer))
  (let ((text (buffer-text buffer)))
    (loop for (token . rest) on (remove :comment (parse-source buffer) :key #'syntax-token-kind)
          when (dylan-top-level-form-p token text)
            collect (make-source-definition :name "begin ... end" :type "top-level-form" :buffer buffer
                                            :start (syntax-token-start token)
                                            :end (syntax-token-end (or (syntax-token-mate token) token)))
          when (dylan-definition-token-p token text)
            append
            (let* ((type (dylan-definition-type-token rest))
                   (name (dylan-definition-name-token type rest))
                   (close (or (syntax-token-mate token)
                              (find-if (lambda (item)
                                         (and (null (syntax-token-parent item))
                                              (equal ";" (syntax-token-key item))))
                                       rest :end (position-if (lambda (item) (dylan-definition-token-p item text)) rest)))))
              ;; A directive may be incomplete while the user is typing it.
              (when name
                (let* ((name-string (token-source-text name text))
                       (type-string (syntax-token-key type))
                       (signature (make-dylan-signature
                                   :name name-string :type type-string
                                   :parameters (dylan-signature-parameters-from-tokens
                                                type-string (cdr (member name rest)) text))))
                  (list (make-source-definition
                         :name name-string :type type-string :buffer buffer :signature signature
                         :start (syntax-token-start token)
                         :end (syntax-token-end (or close name))))))))))

(defun editor-definitions (editor)
  "Return current source definitions from the open buffers in EDITOR."
  (loop for buffer in (editor-buffers editor)
        append (buffer-definitions (buffer-major-mode buffer) buffer)))

(defun source-name-prefix-p (prefix name)
  (and (<= (length prefix) (length name))
       (string-equal prefix name :end2 (length prefix))))

(defun xml-element-completions (buffer prefix)
  "Return longer element names in BUFFER matching the case-sensitive PREFIX."
  (remove-duplicates
   (loop for token in (parse-source buffer)
         for name = (syntax-token-key token)
         when (and name (< (length prefix) (length name))
                   (string= prefix name :end2 (length prefix)))
           collect name)
   :test #'string= :from-end t))

(defun source-atom-completions (buffer prefix &optional before)
  "Return distinct longer atoms matching PREFIX, preferring nearby earlier atoms."
  (let* ((text (buffer-text buffer))
         (tokens (parse-source buffer))
         (before (or before (length text))))
    (remove-duplicates
     (loop for token in (append (reverse (remove-if-not (lambda (token) (<= (syntax-token-end token) before)) tokens))
                               (remove-if (lambda (token) (<= (syntax-token-end token) before)) tokens))
           when (eq (syntax-token-kind token) :atom)
             append (let ((name (token-source-text token text)))
                      (when (and (> (length name) (length prefix)) (source-name-prefix-p prefix name))
                        (list name))))
     :test #'string-equal :from-end t)))


(defmethod definition-interval ((point bp))
  (let* ((buffer (bp-buffer point))
         (offset (bp->char-index point))
         (definition (find-if (lambda (definition)
                                (<= (source-definition-start definition) offset
                                    (source-definition-end definition)))
                              (buffer-definitions (buffer-major-mode buffer) buffer)
                              :from-end t)))
    (cond (definition (definition-interval definition))
          ((not (typep (buffer-major-mode buffer) 'language-mode))
           (let ((node (bp-node point)))
             (when node (make-interval (interval-start-bp node) (interval-end-bp node))))))))

(defun relevant-function-interval (point)
  (or (and (typep (buffer-major-mode (bp-buffer point)) 'language-mode)
           (definition-interval point))
      (multiple-value-call #'make-interval (atom-under-bp point))))

(defun source-definition-boundary (point forward)
  "Find the next definition end or previous definition start relative to POINT."
  (let* ((buffer (bp-buffer point)) (offset (bp->char-index point))
         (definitions (buffer-definitions (buffer-major-mode buffer) buffer))
         (boundary (if forward #'source-definition-end #'source-definition-start))
         (definition (find-if (lambda (item) (if forward (> item offset) (< item offset)))
                              definitions :key boundary :from-end (not forward))))
    (if definition (char-index->bp buffer (funcall boundary definition))
        (copy-bp (if forward (interval-end-bp buffer) (interval-start-bp buffer)) :moving nil))))
