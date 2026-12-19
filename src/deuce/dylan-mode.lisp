;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Dylan mode

(defclass dylan-mode (language-mode) ())

(register-major-mode :dylan 'dylan-mode "dylan" "dyl")

(defmethod mode-name ((mode dylan-mode)) "Dylan")
(defmethod source-file-type ((mode dylan-mode)) :dylan)


;/ Dylan parsing

(defun dylan-word-character-p (character)
  (or (alphanumericp character) (find character "!$`%^&*_-+=|~?<>:@")))

(defun dylan-block-comment-end (text start)
  (loop with depth = 1 for index from (+ start 2) below (length text)
        when (source-prefix-p "/*" text index) do (incf depth) (incf index)
        when (source-prefix-p "*/" text index)
          do (when (zerop (decf depth)) (return (+ index 2)))
             (incf index)
        finally (return (length text))))

(defun dylan-lexemes (text)
  (loop with start = 0 while (< start (length text))
        for char = (char text start)
        for end = (cond ((source-prefix-p "//" text start)
                         (or (position #\Newline text :start start) (length text)))
                        ((source-prefix-p "/*" text start) (dylan-block-comment-end text start))
                        ((find char "\"'") (scan-quoted-text text start :escape #\\))
                        ((or (source-prefix-p "::" text start) (source-prefix-p "==" text start)) (+ start 2))
                        ((dylan-word-character-p char)
                         (loop for index from (1+ start) below (length text)
                               when (or (not (dylan-word-character-p (char text index)))
                                        (source-prefix-p "::" text index) (source-prefix-p "==" text index))
                                 return index
                               finally (return (length text))))
                        (t (1+ start)))
        unless (source-space-p char)
          collect (make-syntax-token :start start :end end
                                     :kind (cond ((or (source-prefix-p "//" text start)
                                                      (source-prefix-p "/*" text start)) :comment)
                                                 ((find char "\"'") :string)
                                                 (t :atom))
                                     :key (string-downcase (subseq text start end)))
        do (setf start end)))

(defparameter *dylan-definition-modifiers*
  '("abstract" "concrete" "closed" "open" "primary" "free" "sealed" "inline"
    "sideways" "functional" "inline-only" "not-inline" "thread" "dynamic"
    "atomic" "may-inline" "default-inline"))
(defparameter *dylan-block-definitions* '("function" "method" "class" "macro" "module" "library"))
(defparameter *dylan-block-words*
  '("begin" "block" "case" "for" "if" "select" "unless" "until" "while"))
(defparameter *dylan-branch-words* '("else" "elseif" "cleanup" "exception" "afterwards" "finally"))

(defun dylan-definition-type-token (tokens)
  (find-if-not (lambda (token)
                 (or (eq (syntax-token-kind token) :comment)
                     (member (syntax-token-key token) *dylan-definition-modifiers* :test #'equal)))
               tokens))

(defmethod scan-source ((mode dylan-mode) text)
  (let ((tokens (dylan-lexemes text))
        (definition-type nil)
        (closer nil))
    (loop for (token . following) on tokens
          for word = (syntax-token-key token)
          for end-label = (and closer (eq (syntax-token-kind token) :atom)
                               (or (member word *dylan-block-words* :test #'equal)
                                   (member word *dylan-block-definitions* :test #'equal))
                               (not (find #\Newline text :start (syntax-token-end closer)
                                                         :end (syntax-token-start token))))
          do (setf closer (when end-label closer))
             (when (eq (syntax-token-kind token) :atom)
               (cond
                 (end-label
                  (setf (syntax-token-end closer) (syntax-token-end token)
                        (syntax-token-kind token) :end-label
                        closer nil))
                 ((equal word "define")
                  (setf definition-type (dylan-definition-type-token following))
                  (when (and definition-type (member (syntax-token-key definition-type)
                                                     *dylan-block-definitions* :test #'equal))
                    (setf (syntax-token-kind token) :open (syntax-token-key token) :block)))
                 ((equal word "end")
                  (setf (syntax-token-kind token) :close (syntax-token-key token) :block
                        closer token))
                 ((or (member word *dylan-block-words* :test #'equal)
                      (and (equal word "method") (not (eq token definition-type))))
                  (setf (syntax-token-kind token) :open (syntax-token-key token) :block))
                 ((find word '("(" "[" "{") :test #'equal)
                  (setf (syntax-token-kind token) :open))
                 ((find word '(")" "]" "}") :test #'equal)
                  (setf (syntax-token-kind token) :close
                        (syntax-token-key token) (cdr (assoc word '((")" . "(") ("]" . "[") ("}" . "{"))
                                                            :test #'equal)))))))
    (remove :end-label tokens :key #'syntax-token-kind)))

(defun dylan-definition-token-p (token text)
  (and (null (syntax-token-parent token))
       (string-equal "define" text :start2 (syntax-token-start token)
                                   :end2 (syntax-token-end token))))

;/ Dylan sections

(defclass dylan-section (definition-section)
  ((signature :initform nil :accessor cached-dylan-signature)
   (signature-tick :initform nil :accessor cached-dylan-signature-tick)))
(defclass dylan-header-section (basic-section) ())

;/ Dylan definition nodes

(defclass dylan-definition-node (definition-node) ())
(defclass dylan-header-node (header-node) ())

(defmethod make-section-node ((section dylan-section))
  (make-instance 'dylan-definition-node :section section))

(defmethod make-section-node ((section dylan-header-section))
  (make-instance 'dylan-header-node :section section))

;/ Dylan sectionizer

(defun definition-line-start (text index)
  (let ((newline (position #\Newline text :end index :from-end t)))
    (if newline (1+ newline) 0)))

(defun dylan-top-level-form-p (token text)
  (and (null (syntax-token-parent token))
       (eq (syntax-token-kind token) :open)
       (eq (syntax-token-key token) :block)
       (string-equal "begin" text :start2 (syntax-token-start token)
                                   :end2 (syntax-token-end token))))

(defmethod source-section-boundaries ((mode dylan-mode) text)
  ;; Make each top-level definition an independently reusable section.
  (loop with previous = nil
        with leading-comment = nil
        for token in (link-syntax-tokens (scan-source mode text))
        for offset = (syntax-token-start token)
        for line = (definition-line-start text offset)
        for definition = (or (dylan-definition-token-p token text) (dylan-top-level-form-p token text))
        for start = (or leading-comment line)
        when (and definition (plusp start) (not (eql previous line))) collect start
        when definition do (setf previous line)
        do (if (and (eq (syntax-token-kind token) :comment)
                    (every #'source-space-p (subseq text line offset)))
               (unless leading-comment (setf leading-comment line))
               (setf leading-comment nil))))

(defun dylan-module-name (buffer)
  "Read the Module field of a Dylan source header, if present."
  (let* ((text (buffer-text buffer))
         (first-form (find-if (lambda (token)
                                (or (dylan-definition-token-p token text) (dylan-top-level-form-p token text)))
                              (parse-source buffer)))
         (limit (if first-form (syntax-token-start first-form) (length text))))
    (loop for start = 0 then (1+ end)
          while (< start limit)
          for end = (or (position #\Newline text :start start :end limit) limit)
          when (and (>= (- end start) 7) (string-equal "Module:" text :start2 start :end2 (+ start 7)))
            return (string-trim '(#\Space #\Tab) (subseq text (+ start 7) end)))))

(defmethod make-source-section ((mode dylan-mode) text)
  (let ((form (find-if (lambda (token)
                         (or (dylan-definition-token-p token text) (dylan-top-level-form-p token text)))
                       (link-syntax-tokens (scan-source mode text)))))
    (make-instance (if form 'dylan-section 'dylan-header-section) :text text)))

(defmethod mode-command-binding ((mode dylan-mode) command-set gesture prefix)
  (or (call-next-method)
      (and (null prefix)
           (or (and (equal gesture '(:shift :f2)) :edit-definition)
               (and (eq (command-set-name command-set) :emacs)
                    (cdr (assoc gesture '(((:control :alt :a) . :start-definition)
                                          ((:control :alt :e) . :end-definition)
                                          ((:control :shift :a) . :show-source-signature)
                                          ((:alt :|.|) . :edit-definition))
                                :test #'equal)))))))

;/ Dylan signatures

(defstruct dylan-signature type name parameters)

(defun token-source-text (token text)
  (subseq text (syntax-token-start token) (syntax-token-end token)))

(defun dylan-definition-name-token (type-token following)
  (let ((name (second (member type-token following))))
    (and name (eq (syntax-token-kind name) :atom)
         (not (member (syntax-token-key name) '("define" ";" "=" ",") :test #'equal))
         name)))

(defun dylan-required-parameter (tokens text domain)
  (let ((start (first tokens)) (end (car (last tokens))))
    (when start
      (if domain
          (subseq text (syntax-token-start start) (syntax-token-end end))
          (let* ((specializer (find-if (lambda (token)
                                        (and (eq (syntax-token-parent token) (syntax-token-parent start))
                                             (member (syntax-token-key token) '("::" "==") :test #'equal)))
                                      (rest tokens)))
                 (value (second (member specializer tokens))))
            (if value
                (let ((type (subseq text (syntax-token-start value) (syntax-token-end end))))
                  (if (equal "==" (syntax-token-key specializer))
                      (format nil "singleton(~A)" type)
                      type))
                "<object>"))))))

(defun dylan-signature-parameters-from-tokens (type tokens text)
  (let* ((domain (equal type "domain"))
         (open (first tokens))
         (close (and open (syntax-token-mate open))))
    (when (and close (equal "(" (syntax-token-key open))
               (or domain (member type '("function" "generic" "method") :test #'equal)))
      (let ((parameters nil) (parameter nil))
        (loop for (token . following) on (rest tokens) until (eq token close)
              for key = (syntax-token-key token)
              for outer = (eq (syntax-token-parent token) open)
              do (cond ((and outer (equal key "#") (first following)
                             (member (syntax-token-key (first following))
                                     '("rest" "key" "all-keys" "next") :test #'equal))
                        (return-from dylan-signature-parameters-from-tokens (nreverse parameters)))
                       ((and outer (equal key ","))
                        (when parameter
                          (push (dylan-required-parameter (nreverse parameter) text domain) parameters)
                          (setf parameter nil)))
                       (t (push token parameter))))
        (when parameter (push (dylan-required-parameter (nreverse parameter) text domain) parameters))
        (nreverse parameters)))))

(defun find-dylan-signature (text tokens)
  (loop for (token . following) on tokens
        when (dylan-top-level-form-p token text)
          return (make-dylan-signature :type "top-level-form" :name "begin ... end")
        when (dylan-definition-token-p token text)
          do (let* ((following (remove :comment following :key #'syntax-token-kind))
                    (type (dylan-definition-type-token following))
                    (name (dylan-definition-name-token type following)))
               (when name
                 (return (make-dylan-signature :type (syntax-token-key type)
                                               :name (token-source-text name text)
                                               :parameters (dylan-signature-parameters-from-tokens
                                                            (syntax-token-key type) (cdr (member name following)) text)))))))

(defmethod section-definition-signature ((section dylan-section))
  (with-deuce-edit-lock
    (let ((tick (section-modification-tick section)))
      (unless (eql tick (cached-dylan-signature-tick section))
        (let ((text (section-string section)) (mode (find-mode :dylan)))
          (setf (cached-dylan-signature section) (find-dylan-signature text (link-syntax-tokens (scan-source mode text)))
                (cached-dylan-signature-tick section) tick)))
      (cached-dylan-signature section))))

(defmethod section-definition-name ((section dylan-section))
  (let ((signature (section-definition-signature section)))
    (when signature (dylan-signature-name signature))))

(defmethod section-definition-type ((section dylan-section))
  (let ((signature (section-definition-signature section)))
    (when signature (dylan-signature-type signature))))

(defun compute-buffer-signatures (buffer)
  "Refresh cached source signatures for BUFFER's sections."
  (dolist (node (buffer-nodes buffer) buffer)
    (node-definition-signature node)))

(defun compute-file-signatures (pathname editor)
  "Visit PATHNAME in EDITOR and refresh the buffer's cached source signatures."
  (compute-buffer-signatures (visit-file editor pathname)))

;/ Dylan comments and indentation

(defmethod do-insert-comment ((mode dylan-mode) line &key column)
  (insert-line-comment line column "// "))

(defmethod do-indent-line ((mode dylan-mode) (line text-line))
  (syntax-indentation line :branch-p
                     (lambda (token)
                       (member (syntax-token-key token) *dylan-branch-words* :test #'equal))))

(defmethod do-comment-region ((mode dylan-mode) interval comment-p)
  (let ((text (with-output-to-string (stream)
                (do-lines (lambda (line start end last)
                            (let ((contents (line-contents line)))
                              ; Comment out the line only if the start index is zero and
                              ; the end index is not zero.
                              (when (and (zerop start) (plusp end))
                                (cond (comment-p (write-string "// " stream))
                                      ((and (>= end 3) (source-prefix-p "// " contents 0))
                                       (setf start 3))))
                              (write-string contents stream :start start :end end)
                              (unless last (terpri stream))))
                          interval))))
    (replace-interval! interval text)))

(defmethod insert-closing-construct! ((mode dylan-mode) point)
  (let* ((open (unmatched-source-opener point))
         (key (and open (syntax-token-key open)))
         (close (case key (:block "end;")
                          (otherwise (cdr (assoc key '(("(" . ")") ("[" . "]") ("{" . "}"))
                                                        :test #'equal))))))
    (unless close (error "There is no open Dylan construct here."))
    (insert! point close)))
