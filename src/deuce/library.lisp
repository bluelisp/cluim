;;; Module:       Dylan-User
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.deuce
  (:use #:cl)
  (:export #:buffer #:make-buffer #:make-empty-buffer #:buffer-name
           #:buffer-nodes #:buffer-start-node #:buffer-end-node #:buffer-source-container
           #:node #:section-node #:header-node #:definition-node #:make-section-node #:add-node! #:remove-node!
           #:node-definition-signature #:node-definition-name #:node-definition-type
           #:buffer-contains-section-p #:line-section #:line-node #:bp-node #:node-buffer #:node-section #:node-next #:node-previous
           #:section #:make-section #:make-empty-section #:section-text #:section-nodes
           #:section-container #:section-home-buffer #:section-modification-tick #:definition-section
           #:section-definition-signature #:section-definition-name #:section-definition-type
           #:insert-section-line! #:delete-section-line!
           #:source-container #:make-source-container #:container-pathname #:container-text
           #:container-sections #:container-buffers #:container-home-buffer
           #:container-modified-p #:container-read-only-p #:resection-container
           #:interval-buffer #:copy-interval #:do-lines #:do-characters #:count-characters
           #:bp-within-interval-p #:interval-read-only-p
           #:buffer-text #:buffer-read-only-p #:buffer-modified-p #:buffer-modification-tick #:mark-buffer-saved
           #:buffer-line #:count-lines #:text-line #:line-contents #:line-length
           #:line-number #:line-next #:line-previous #:line-bps #:line-start #:line-end
           #:line-next-in-buffer #:line-previous-in-buffer #:line-less-p #:section-less-p
           #:bp #:simple-bp #:permanent-bp #:make-bp #:copy-bp #:moving-bp-p
           #:bp-buffer #:bp-line #:bp-index #:bp= #:bp< #:move-bp! #:kill-bp!
           #:bp-character #:bp-character-before #:bp-looking-at-p
           #:bp->char-index #:char-index->bp
           #:start-of-line-p #:end-of-line-p #:increment-bp! #:decrement-bp!
           #:interval #:make-interval #:interval-start-bp #:interval-end-bp
           #:interval-text #:insert! #:delete! #:replace-interval!
           #:string-search #:string-reverse-search #:boyer-search #:buffer-search
           #:undo! #:redo! #:undo-all! #:redo-all! #:undo-history-state
           #:buffer-pathname #:open-file-buffer #:save-buffer #:save-buffer-as
           #:revert-buffer #:resection-buffer #:file-buffer-conflict
           #:mode #:major-mode #:minor-mode #:overwrite-mode #:buffer-minor-modes #:mode-initial-minor-modes #:mode-command-binding
           #:fundamental-mode #:text-mode #:language-mode #:dylan-mode #:xml-mode
           #:dylan-section #:dylan-definition-node #:dylan-signature #:dylan-signature-type
           #:dylan-signature-name #:dylan-signature-parameters #:xml-section #:xml-node #:xml-header-node
           #:dylan-module-name #:compute-file-signatures #:compute-buffer-signatures
           #:buffer-major-mode #:mode-name #:source-file-type #:source-section-boundaries #:comment-region! #:insert-closing-construct! #:register-major-mode
           #:find-mode #:find-mode-from-keyword #:find-mode-from-file-type #:find-mode-from-pathname
           #:enter-mode #:exit-mode #:execute-mode-command #:do-indent-line #:indent-line! #:do-indent-region #:indent-region! #:indent-rigidly!
           #:do-insert-comment
           #:syntax-table #:character-syntax #:copy-syntax-table #:copy-syntax-table-into!
           #:word-syntax-table #:atom-syntax-table #:list-syntax-table
           #:word-syntax #:atom-syntax #:list-syntax
           #:+word-alphabetic+ #:+word-delimiter+
           #:make-interval-input-stream #:with-interval-input-stream #:with-interval-output-stream
           #:make-interval-stream #:interval-stream #:interval-stream-position #:adjust-interval-stream-position
           #:interval-stream-size #:interval-stream-at-end-p #:interval-stream-contents
           #:move-over-characters #:move-over-lines #:move-over-atoms #:move-over-words #:move-over-expressions #:move-up-or-down-expressions #:replace-all! #:matching-lines #:sort-interval-lines!
           #:move-over-lists #:move-up-or-down-lists
           #:buffer-definitions #:editor-definitions #:source-definition
           #:source-definition-name #:source-definition-type #:source-definition-buffer #:source-definition-signature
           #:source-name-prefix-p #:source-atom-completions #:xml-element-completions
           #:make-definition-view #:make-definition-browsing-buffer #:refresh-definition-browsing-buffer
           #:source-home-point #:shared-buffer-source-homes #:save-shared-buffer-sources
           #:definition-interval #:source-definition-boundary #:relevant-function-interval #:atom-under-bp #:do-atom-under-bp
           #:line-index->line #:line-index->bp #:line->line-index #:bp->line-index
           #:move-forward-or-backward! #:forward-over #:forward-over! #:forward-until
           #:backward-over #:backward-over! #:backward-until
           #:make-kill-history #:add-to-kill-ring #:yank-from-kill-ring
           #:next-kill-ring-element
           #:command-set #:command-set-name #:find-command-set #:command-set-binding
           #:copy-command-set #:register-command-set #:do-command-set-bindings
           #:start-incremental-search #:continue-incremental-search #:finish-incremental-search
           #:isearch-current #:isearch-backspace #:isearch-recover #:incremental-search-origin
           #:isearch-entry-query #:isearch-entry-direction #:isearch-entry-match
           #:isearch-entry-failed #:isearch-entry-wrapped
           #:make-keyboard-macro #:start-keyboard-macro #:finish-keyboard-macro
           #:abort-keyboard-macro-definition #:record-keyboard-macro-item #:replay-keyboard-macro
           #:shell-mode #:shell-buffer #:make-shell-buffer #:shell-input-interval
           #:shell-command #:shell-input-complete-p #:shell-input-active-p #:shell-point-ready-p
           #:process-shell-input #:finish-shell-input #:recall-shell-input #:trim-shell-output-history
           #:mail-mode #:mail-buffer #:make-mail-buffer #:parse-mail-buffer #:send-mail-buffer #:insert-mail-signature! #:mail-divider-line-p
           #:mail-message #:mail-message-headers #:mail-message-body #:mail-header
           #:make-sendmail-transport
           #:make-numeric-argument #:numeric-argument-value #:numeric-argument-state #:accumulate-numeric-argument
           #:numeric-argument-from-typing-p #:numeric-argument-character
           #:save-point-in-register #:restore-point-from-register #:save-string-in-register #:string-from-register
           #:editor-registers
           #:editor #:basic-editor #:make-editor #:editor-buffers #:add-buffer #:remove-buffer
           #:find-buffer #:find-buffer-from-pathname #:visit-file))
