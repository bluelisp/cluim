;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ XML syntax tables

(defparameter *xml-word-syntax* (copy-syntax-table *default-word-syntax*))
(defparameter *xml-atom-syntax*
  (let ((table (copy-syntax-table *default-atom-syntax*)))
    ; In atom syntax table, '<' and '>' are separator characters
    (setf (character-syntax #\< table) +atom-delimiter+
          (character-syntax #\> table) +atom-delimiter+)
    table))
(defparameter *xml-list-syntax*
  (let ((table (copy-syntax-table *default-list-syntax*)))
    ; In list syntax table, '<' and '>' are open and close characters
    (setf (character-syntax #\< table) +list-open+
          (character-syntax #\> table) +list-close+)
    table))

;/ XML mode

(defclass xml-mode (language-mode) ()
  (:default-initargs :word-syntax *xml-word-syntax* :atom-syntax *xml-atom-syntax*
                     :list-syntax *xml-list-syntax*))

(register-major-mode :xml 'xml-mode "xml" "xhtml" "svg" "xsl" "xslt")

(defmethod mode-name ((mode xml-mode)) "XML")
(defmethod source-file-type ((mode xml-mode)) :xml)


(defmethod do-atom-under-bp ((mode xml-mode) point)
  (multiple-value-bind (start end) (call-next-method)
    ; Some characters are magic at the beginning of an atom
    ; Skip them, unless the user is right on top of one
    (when (and (not (bp= point start)) (bp< start end) (find (bp-character start) "+-~?/"))
      (increment-bp! start))
    (values start end)))

;/ XML motion primitives

(defun xml-tag-end (text start &key declaration)
  (loop with brackets = 0 for index from start below (length text)
        for char = (char text index)
        do (cond ((find char "\"'") (setf index (1- (scan-quoted-text text index))))
                 ((and declaration (char= char #\[)) (incf brackets))
                 ((and declaration (char= char #\])) (decf brackets))
                 ((and (zerop brackets) (char= char #\>)) (return (1+ index))))
        finally (return (length text))))

(defun xml-tag-name (text start end)
  (subseq text start (position-if (lambda (char) (or (source-space-p char) (find char "/>")))
                                  text :start start :end end)))

(defun xml-delimited-end (text start delimiter)
  (let ((end (search delimiter text :start2 start)))
    (if end (+ end (length delimiter)) (length text))))

(defmethod scan-source ((mode xml-mode) text)
  (loop with start = 0 while (< start (length text))
        for char = (char text start)
        for kind = :atom
        for key = nil
        for end =
          (cond
            ((source-prefix-p "<!--" text start)
             (setf kind :comment)
             (xml-delimited-end text (+ start 4) "-->"))
            ((source-prefix-p "<![CDATA[" text start)
             (xml-delimited-end text (+ start 9) "]]>"))
            ((source-prefix-p "<?" text start)
             (xml-delimited-end text (+ start 2) "?>"))
            ((source-prefix-p "<!" text start)
             (xml-tag-end text (+ start 2) :declaration t))
            ((char= char #\<)
             (let* ((closing (source-prefix-p "</" text start))
                    (end (xml-tag-end text (1+ start)))
                    (empty (and (>= (- end start) 3) (char= (char text (- end 2)) #\/))))
               (setf kind (cond (closing :close) (empty :atom) (t :open))
                     key (xml-tag-name text (+ start (if closing 2 1)) end))
               end))
            ((source-space-p char) (1+ start))
            (t (or (position-if (lambda (c) (or (source-space-p c) (char= c #\<)))
                                text :start (1+ start))
                   (length text))))
        unless (source-space-p char)
          collect (make-syntax-token :start start :end end :kind kind :key key)
        do (setf start end)))

;/ XML sections

(defclass xml-section (basic-section) ())
(defclass xml-header-section (xml-section) ())

;/ XML nodes

(defclass xml-node (section-node) ())
(defclass xml-header-node (header-node) ())

(defmethod make-section-node ((section xml-section))
  (make-instance 'xml-node :section section))

(defmethod make-section-node ((section xml-header-section))
  (make-instance 'xml-header-node :section section))

(defun first-xml-element (mode text)
  (find-if (lambda (token)
             (and (member (syntax-token-kind token) '(:open :atom)) (syntax-token-key token)))
           (scan-source mode text)))

(defmethod source-section-boundaries ((mode xml-mode) text)
  (let ((root (first-xml-element mode text)))
    (when (and root (plusp (syntax-token-start root)))
      (list (syntax-token-start root)))))

(defmethod make-source-section ((mode xml-mode) text)
  (make-instance (if (first-xml-element mode text) 'xml-section 'xml-header-section) :text text))

(defmethod mode-command-binding ((mode xml-mode) command-set gesture prefix)
  (or (call-next-method)
      (and (null prefix) (eq (command-set-name command-set) :emacs)
           (cdr (assoc gesture '(((:control :alt :a) . :start-definition)
                                 ((:control :alt :e) . :end-definition))
                       :test #'equal)))))

;/ XML indentation

(defmethod do-indent-line ((mode xml-mode) (line text-line))
  (syntax-indentation line))

;/ XML comments

(defmethod do-insert-comment ((mode xml-mode) line &key column)
  (insert-line-comment line column "<!-- " "-->"))

(defmethod do-comment-region ((mode xml-mode) interval comment-p)
  (let* ((text (interval-text interval)) (size (length text)))
    (cond (comment-p
           (when (search "--" text) (error "An XML comment cannot contain two consecutive hyphens."))
           (replace-interval! interval (format nil "<!-- ~A -->" text)))
          ((and (>= size 9) (source-prefix-p "<!-- " text 0)
                (source-prefix-p " -->" text (- size 4)))
           (replace-interval! interval (subseq text 5 (- size 4))))
          ((and (>= size 7) (source-prefix-p "<!--" text 0)
                (source-prefix-p "-->" text (- size 3)))
           (replace-interval! interval (subseq text 4 (- size 3))))
          (t (error "Select a complete XML comment to uncomment it.")))))

(defmethod insert-closing-construct! ((mode xml-mode) point)
  (let ((open (unmatched-source-opener point)))
    (unless (and open (plusp (length (syntax-token-key open))))
      (error "There is no unclosed XML tag here."))
    (insert! point (format nil "</~A>" (syntax-token-key open)))))
