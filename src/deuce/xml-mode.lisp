;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ XML syntax tables

(defconstant $xml-word-syntax (make <syntax-table>) (declare (dylan-type $xml-word-syntax <syntax-table>)))
(defconstant $xml-atom-syntax (make <syntax-table>) (declare (dylan-type $xml-atom-syntax <syntax-table>)))
(defconstant $xml-list-syntax (make <syntax-table>) (declare (dylan-type $xml-list-syntax <syntax-table>)))

(defun initialize-xml-syntax-tables () (declare (dylan-results))
  (copy-syntax-table-into! $default-word-syntax $xml-word-syntax)
  (funcall ; In atom syntax table, '<' and '>' are separator characters
  copy-syntax-table-into! $default-atom-syntax $xml-atom-syntax)
  (let ((table (%syntax-table $xml-atom-syntax))))
  (setf (aref table (as <integer> #\<)) $atom-delimiter)
  (setf (aref table (as <integer> #\>)) $atom-delimiter)
  (funcall ; In list syntax table, '<' and '>' are open and close characters
  copy-syntax-table-into! $default-list-syntax $xml-list-syntax)
  (let ((table (%syntax-table $xml-list-syntax))))
  (setf (aref table (as <integer> #\<)) $list-open)
  (setf (aref table (as <integer> #\>)) $list-close)
  nil)

(initialize-xml-syntax-tables)


;/ XML mode

(defclass <xml-mode> (<text-mode>) ((dylan-slot
  keyword :word-syntax = $xml-word-syntax) (dylan-slot
  keyword :atom-syntax = $xml-atom-syntax) (dylan-slot
  keyword :list-syntax = $xml-list-syntax)) (declare (dylan-modifiers open)))

(defmethod initialize-major-mode
    ((mode <xml-mode>) &key (command-set (mode-command-set mode))) (declare (dylan-results))
  (next-method)
  ; Install some XML mode commands
  (let ((nothing 0)))
  (let ((shift $shift-key)))
  (let ((control $control-key)))
  (let ((meta $meta-key)))
  (let ((control+meta (logior $control-key $meta-key))))
  (let ((control+shift (logior $control-key $shift-key))))
  (let ((meta+shift (logior $meta-key $shift-key))))
  (let ((command-set (copy-command-set command-set))))
  (setf (mode-command-set mode) command-set)
  ;--- It would be nice to share the following with <dylan-mode>,
  ;--- perhaps by putting these bindings into <language-mode>
  (dylan-select command-set-name (command-set)
    :|emacs| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector #\f control+meta forward-expression)
                    (vector #\b control+meta backward-expression)
                    (vector #\u control+meta up-expression)
                    (vector #\d control+meta down-expression)
                    (vector #\a control+meta start-of-definition)
                    (vector #\e control+meta end-of-definition)
                    (vector :|right| meta forward-expression)
                    (vector :|left| meta backward-expression)
                    (vector :|up| meta up-expression)
                    (vector :|down| meta down-expression)
                    (vector :|prior| meta start-of-definition)
                    (vector :|next| meta end-of-definition)
                    (vector :|delete| control+meta delete-expression)
                    (vector :|backspace| control+meta rubout-expression)
                    (vector #\k control+meta delete-expression)
                    (vector #\t control+meta transpose-expressions)
                    (vector #\; control insert-comment)
                    (vector :|tab| control insert-tab)
                    (vector :|tab| nothing indent-line)
                    (vector #\\ control+meta indent-region)
                    (vector #\q control+meta indent-expression)
                    (vector #\) meta xml-insert-close-element)
                    (vector #\i control+meta complete-name))
      (let ((command-table (control-x-command-table command-set))))
      (add-commands! command-table
                    (vector #\; control comment-region))
      (let ((command-table (escape-command-table command-set))))
      (add-commands! command-table
                    (vector #\f control forward-expression)
                    (vector #\b control backward-expression)
                    (vector #\u control up-expression)
                    (vector #\d control down-expression)
                    (vector #\a control start-of-definition)
                    (vector #\e control end-of-definition)
                    (vector :|delete| control delete-expression)
                    (vector :|backspace| control rubout-expression)
                    (vector #\k control delete-expression)
                    (vector #\t control transpose-expressions)
                    (vector #\\ control indent-region)
                    (vector #\q control indent-expression)
                    (vector #\) nothing xml-insert-close-element)
                    (vector #\i control complete-name))
    :|windows| =>
      (let ((command-table (standard-command-table command-set))))
      (add-commands! command-table
                    (vector :|right| meta forward-expression)
                    (vector :|left| meta backward-expression)
                    (vector :|up| meta up-expression)
                    (vector :|down| meta down-expression)
                    (vector :|prior| meta start-of-definition)
                    (vector :|next| meta end-of-definition)
                    (vector :|tab| nothing indent-region)
                    (vector #\i control insert-tab))
    otherwise =>
      (vector))
  command-set)

(progn
  (setf (gethash *keyword->major-mode* :|xml|) <xml-mode>)
  (setf (gethash *file-type->major-mode* :|xml|) <xml-mode>)
  (setf (gethash *file-type->major-mode* :|xsl|) <xml-mode>))

(defmethod mode-name
    ((mode <xml-mode>)) (declare (dylan-results (name <byte-string>)))
  "XML")

(defmethod source-file-type
    ((mode <xml-mode>)) (declare (dylan-results file-type))
  :|xml|)


;/ XML sections

(defclass <xml-section> (<basic-section>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<xml-section>))
(define-domain initialize sealed <xml-section>)


;/ XML nodes

(defclass <xml-node> (<section-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<xml-node>))
(define-domain initialize sealed <xml-node>)

(defclass <xml-header-node> (<header-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<xml-header-node>))
(define-domain initialize sealed <xml-header-node>)


;/ XML "expressions"

(defmethod do-atom-under-bp
    ((mode <xml-mode>) (bp <basic-bp>))
 (declare (dylan-results (sbp <basic-bp>) (ebp <basic-bp>)))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (let ((sbp (cond ((eq (atom-syntax (bp-character-before bp)) $atom-delimiter)
               (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
             (t
               (move-over-atoms bp -1 :interval node))))))
  (let ((ebp (move-over-atoms sbp 1 :interval node))))
  ; Some characters are magic at the beginning of an atom
  ; Skip them, unless the user is right on top of one
  (when (and (not (equal bp sbp))
        (member? (bp-character sbp) (vector #\+ #\- #\~ #\? #\/)))
    (increment-bp! sbp))
  (values sbp ebp))

(defmethod do-move-over-expressions
    ((mode <xml-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (move-over-xml-tags bp n :fixup? fixup? :interval interval))

(defmethod do-move-up-or-down-expressions
    ((mode <xml-mode>) (bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (move-up-or-down-xml-tags bp n :fixup? fixup? :interval interval))

(define-command xml-insert-close-element frame
    "Insert a close element to match the previous open element."
  ;---*** Find the previous unclosed begin tag, then close it
)


;/ XML motion primitives

(defmethod move-over-xml-tags
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (bp-buffer bp))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (block return
    (let ((bp (copy-bp bp))) (declare (dylan-type bp <basic-bp>)))
    (unless (equal n 0)
      (let ((reverse? (< n 0))))
      (let ((limit (cond (reverse? (interval-start-bp interval)) (t (interval-end-bp interval))))) (declare (dylan-type limit <basic-bp>)))
      (local (local-method true (ch)
              (ignore ch)
              (values t nil))
            (local-method non-whitespace? ((ch <byte-character>))
              (cond ((any-whitespace-char? ch) (values nil nil))
              (t (values t t)))))
      (loop for i :: <integer> from 0 below abs (n) do
        (when (equal bp limit)
          (return (and fixup? limit)))
        (move-forward-or-backward! bp non-whitespace? reverse? :interval interval)
        (unless (equal bp limit)
          (let ((start-char (cond (reverse? (bp-character-before bp)) (t (bp-character bp))))))
          (let ((syntax (list-syntax start-char))))
          (let ((nbp (dylan-case
                (or (eq syntax $list-double-quote) (eq syntax $list-single-quote)) =>
                  (move-over-matching-thing! bp start-char reverse? :interval interval)
                (eq syntax (cond (reverse? $list-close) (t $list-open))) =>
                  (move-over-balanced-thing! bp start-char reverse? :interval interval)
                otherwise =>
                  (move-over-atom! bp reverse? :interval interval)))))
          (or nbp (return (and fixup? limit))))))
    bp))

(defmethod move-up-or-down-xml-tags
    ((bp <basic-bp>) (n <integer>)
     &key (fixup? t) (interval (or (bp-node bp) (bp-buffer bp)))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (funcall ;---*** Do this for real by moving in to or out of begin/end tags
  move-up-or-down-lists bp n :fixup? t :interval interval))

(defmethod xml-tag-name
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (tag-name (false-or <byte-string>))
     (empty-element? <boolean>) (end-tag? <boolean>)))
  (dylan-select bp-character (bp)
    #\< =>
      (let ((bp1 (increment-bp! (copy-bp bp)))))
      (let ((bp2 (move-over-atoms bp1 1))))
      (let ((empty? (eq (bp-character bp1) #\/))) (declare (dylan-type empty? <boolean>)))
      (when empty?
        (increment-bp! bp1))
      (when (eq (bp-character bp2) #\>)
        (decrement-bp! bp2))
      (let ((end? (eq (bp-character bp2) #\/))) (declare (dylan-type end? <boolean>)))
      (when end?
        (decrement-bp! bp2))
      (values (as <byte-string> (make-interval bp1 bp2 :in-order? t)) empty? end?)
    #\> =>
      (let ((bp (search bp "<" :reverse? t))))
      (and bp (xml-tag-name bp))
    otherwise =>
      (values nil nil nil)))


;/ XML comments

(defmethod do-insert-comment
    ((mode <xml-mode>) (line <basic-line>) &key column)
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (cond (column
    ;--- This should attempt to insert the comment at the given column
    (let ((bp1 (line-end line))))
    (let ((bp2 (insert-moving! bp1 "	<!-- -->"))))
    (move-over-characters bp2 -3))
  (t
    (let ((bp1 (line-start line))))
    (let ((bp2 (insert-moving! bp1 "	<!-- -->"))))
    (move-over-characters bp2 -3))))

(defmethod do-comment-region
    ((mode <xml-mode>) (region <basic-interval>) &key comment?) (declare (dylan-results))
  (let ((first-line (bp-line (interval-start-bp region)))))
  (let ((last-line (bp-line (interval-end-bp region)))))
  (local (local-method comment ((line <basic-line>) si ei last?)
          (ignore last?)
          (when (eq line first-line)
            (insert-into-line line si "<!-- "))
          (when (eq line last-line)
            (insert-into-line line ei " -->")))
        (local-method uncomment ((line <basic-line>) si ei last?)
          (ignore last?)
          ;---*** How to do this?
        ))
  (do-lines (cond (comment? comment) (t uncomment)) region))


;/ XML indentation

(defmethod do-indent-line
    ((mode <xml-mode>) (line <basic-line>))
 (declare (dylan-results (bp (false-or <basic-bp>)) (dx <integer>) (nchars <integer>)))
  (indent-xml-line mode line))

;--- Can we merge this with 'do-indent-line' and then move the method
;--- up into <language-mode>, sharing the new method with <dylan-mode>?
;--- If so, 'xxx-line-indentation' should be part of the protocol...
(defmethod indent-xml-line
    ((mode <major-mode>) (line <basic-line>) &key definition-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>)) (dx <integer>) (nchars <integer>)))
  (let ((bp1 (line-start line))))
  (let ((bp2 (forward-over bp1 (vector #\Space #\Tab)))))
  (local (local-method insert-indentation!
            ((line <basic-line>) (indentation <integer>))
         (declare (dylan-results (bp <basic-bp>) (nchars <integer>)))
          (cond ((text-line? line)
            (let ((interval (make-interval bp1 bp2 :in-order? t))))
            (let ((old-n (count-characters interval))))
            (let ((new-n (max indentation 0))))
            (delete! interval)
            (let ((spaces (make <byte-string> :size new-n :fill #\Space))))
            (values (insert-moving! bp1 spaces) (- new-n old-n)))
          (t
            (values bp1 0)))))
  (multiple-value-bind (old-indentation new-indentation) (xml-line-indentation mode line :definition-type definition-type))
  (let ((dx (- new-indentation old-indentation))))
  (cond ((equal dx 0)
    (values bp2 0 0))
  (t
    (multiple-value-bind (bp nchars) (insert-indentation! line new-indentation))
    (values bp nchars dx))))

;--- Hey, why is this on <major-mode>?
(defmethod xml-line-indentation
    ((mode <major-mode>) (line <basic-line>) &key definition-type) (declare (dylan-modifiers sealed))
 (declare (dylan-results (old-indentation <integer>) (new-indentation <integer>)))
  (let ((window (frame-window *editor-frame*))) (declare (dylan-type window <basic-window>)))
  (let ((margin (line-margin line mode window))))
  (let ((space-width (string-size window " "))))
  (local (local-method line-indentation
            ((sbp <basic-bp>)) (declare (dylan-results (indentation <integer>)))
          (cond ((text-line? (bp-line sbp))
            (let ((indentation (- (index->position (bp-line sbp) mode window (bp-index sbp)) margin))))
            (floor/ indentation space-width))
          (t
            0))))
  (let ((section (line-section line))))
  (let ((this-bp (line-start line))))
  (let ((this-sbp (forward-over this-bp (vector #\Space #\Tab)))))
  (let ((this-indentation (line-indentation this-sbp))) (declare (dylan-type this-indentation <integer>)))
  (multiple-value-bind (this-name this-empty? this-end?) (xml-tag-name this-sbp))
  (let ((prev-line (line-previous line))))
  (let ((prev-bp (and prev-line (line-start prev-line)))))
  (let ((prev-sbp (and prev-bp (forward-over prev-bp (vector #\Space #\Tab))))))
  (let ((prev-indentation (cond (prev-sbp (line-indentation prev-sbp)) (t 0)))) (declare (dylan-type prev-indentation <integer>)))
  (multiple-value-bind (prev-name prev-empty? prev-end?) (xml-tag-name prev-sbp))
  ;--- Crude, but not entirely ineffective
  (block return
    (cond (this-name
      (cond (this-end?
        (return this-indentation (- prev-indentation 2)))
      (t
        (cond ((and prev-name prev-empty?)
          (return this-indentation prev-indentation))
        (t
          (return this-indentation (+ prev-indentation 2)))))))
    (t
      (cond ((or (not prev-name) (and prev-name prev-empty?))
        (return this-indentation prev-indentation))
      (t
        (return this-indentation (+ prev-indentation 2))))))))
