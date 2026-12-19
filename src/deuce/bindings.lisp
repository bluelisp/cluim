;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Registry of command sets

; Each entry in the table is a command set.

(defun numeric-argument-bindings (modifier-combinations)
  (loop for modifiers in modifier-combinations
        append (loop for digit across "0123456789"
                     collect (cons (append (list nil) modifiers (list (intern (string digit) :keyword)))
                                   :numeric-digit))))

;/ Emacs bindings

(register-command-set
 :emacs
 (append
  (numeric-argument-bindings '((:control) (:alt) (:control :alt)))
  '(((nil :control :f) . :right) ((nil :control :b) . :left)
   ((nil :control :n) . :down) ((nil :control :p) . :up)
   ((nil :control :a) . :home) ((nil :control :e) . :end)
   ((nil :alt :f) . :forward-word) ((nil :alt :b) . :backward-word)
   ((nil :alt :|(|) . :insert-parentheses) ((nil :alt :|)|) . :move-past-close)
   ((nil :control :alt :f) . :forward-list) ((nil :control :alt :b) . :backward-list)
   ((nil :control :alt :a) . :start-section) ((nil :control :alt :e) . :end-section)
   ((nil :control :alt :delete) . :delete-list)
   ((nil :control :alt :backspace) . :rubout-list)
   ((nil :control :alt :k) . :delete-list)
   ((nil :control :alt :t) . :transpose-lists)
   ((nil :control :alt :u) . :up-list) ((nil :control :alt :d) . :down-list)
   ((nil :alt :<) . :start-buffer) ((nil :alt :>) . :end-buffer)
   ((nil :control :d) . :delete) ((nil :alt :d) . :delete-word)
   ((nil :control :delete) . :delete-word) ((nil :alt :delete) . :delete-word)
   ((nil :control :backspace) . :rubout-word) ((nil :alt :backspace) . :rubout-word)
   ((nil :alt :i) . :insert-tab)
   ((nil :control :u) . :universal-argument) ((nil :control :q) . :quoted-insert)
   ((nil :control :-) . :numeric-negative) ((nil :alt :-) . :numeric-negative)
   ((nil :control :alt :-) . :numeric-negative)
   ((nil :control :k) . :kill-line) ((nil :control :o) . :open-line)
   ((nil :control :alt :o) . :split-line) ((nil :alt :^) . :join-lines)
   ((nil :control :|;|) . :insert-comment) ((:control-x :control :|;|) . :comment)
   ((nil :control :j) . :indent-newline) ((nil :control :t) . :transpose-characters)
   ((nil :alt :u) . :uppercase-word) ((nil :alt :l) . :lowercase-word)
   ((nil :alt :c) . :capitalize-word)
   ((nil :control :alt :space) . :exchange-point-stack)
   ((nil :control :<) . :mark-to-start) ((nil :control :>) . :mark-to-end)
   ((nil :control :alt :@) . :mark-next-expression)
   ((nil :control :space) . :mark) ((nil :control :w) . :cut)
   ((nil :alt :w) . :copy) ((nil :control :y) . :yank) ((nil :alt :y) . :yank-next)
   ((nil :control :shift :y) . :paste)
   ((nil :alt :|\\|) . :delete-whitespace) ((nil :alt :%) . :query-replace)
   ((nil :control :%) . :replace-all)
   ((nil :control :x) . :control-x)
   ((nil :control :_) . :undo) ((nil :alt :_) . :redo)
   ((nil :control :shift :u) . :undo) ((nil :control :shift :r) . :redo)
   ((nil :control :s) . :isearch-forward) ((nil :control :r) . :isearch-backward)
   ((nil :control :v) . :page-down) ((nil :alt :v) . :page-up)
   ((nil :control :l) . :recenter) ((nil :control :g) . :cancel)
   ((nil :control :alt :l) . :switch-recent-buffer)
   ((nil :control :prior) . :start-page) ((nil :control :next) . :end-page)
   ((nil :alt :prior) . :start-section) ((nil :alt :next) . :end-section)
   ((nil :alt :home) . :start-section) ((nil :alt :end) . :end-section)
   ((nil :alt :=) . :show-position)
   ((nil :f3) . :find) ((nil :shift :f3) . :find-next) ((nil :control :f3) . :query-replace)
   ((nil :alt :~) . :mark-unmodified)
   ((nil :control :h) . :help-prefix) ((nil :help) . :editor-help) ((nil :f1) . :editor-help)
   ((nil :f5) . :redisplay) ((nil :control :f5) . :recenter) ((nil :insert) . :toggle-overwrite)
   ((nil :alt :g) . :go-to-character)
   ((nil :alt :/) . :dynamic-complete-name)
   ((nil :alt :t) . :transpose-words) ((nil :alt :shift :g) . :go-to-line)
   ((nil :control :c) . :control-c)
   ((nil :escape) . :meta-prefix)
   ((:control-x :control :f) . :open-file) ((:control-x :control :s) . :save-file)
   ((:control-x :control :w) . :save-file-as) ((:control-x :s) . :save-all)
   ((:control-x :control :c) . :exit-editor) ((:control-x :k) . :close-buffer)
   ((:control-x :b) . :switch-buffer) ((:control-x :control :b) . :switch-buffer)
   ((:control-x :control :n) . :new-file)
   ((:control-x :u) . :undo) ((:control-x :control :t) . :transpose-lines)
   ((:control-x :control :u) . :uppercase-region) ((:control-x :control :l) . :lowercase-region)
   ((:control-x :control :x) . :swap-point-mark) ((:control-x :h) . :select-all)
   ((:control-x :|[|) . :start-page) ((:control-x :|]|) . :end-page)
   ((:control-x :tab) . :indent-rigidly) ((:control-x :control :i) . :indent-rigidly)
   ((:control-x :control :m) . :filter-lines)
   ((:control-x :i) . :insert-file) ((:control-x :control :q) . :toggle-read-only)
   ((:control-x :|(|) . :start-macro) ((:control-x :|)|) . :finish-macro)
   ((:control-x :e) . :replay-macro)
   ((:control-x :m) . :send-mail)
   ((:control-x :/) . :save-point) ((:control-x :j) . :restore-point)
   ((:control-x :x) . :save-register-text) ((:control-x :g) . :insert-register-text)
   ((:control-c :control :c) . :submit-buffer)
   ((:control-c :control :s) . :send-mail)
   ((:help-prefix :?) . :help-options) ((:help-prefix :b) . :editor-help)
   ((:help-prefix :c) . :describe-key) ((:help-prefix :k) . :describe-key))))

;/ Windows bindings

(defparameter *windows-bindings*
  (append
   (numeric-argument-bindings '((:control)))
   '(((nil :control :*) . :universal-argument)
    ((nil :control :-) . :numeric-negative)
    ((nil :control :q) . :quoted-insert)
    ((nil :control :a) . :select-all) ((nil :control :x) . :cut)
    ((nil :control :c) . :copy) ((nil :control :v) . :paste)
    ((nil :control :z) . :undo) ((nil :control :shift :z) . :redo)
    ((nil :control :y) . :redo) ((nil :control :delete) . :delete-word)
    ((nil :control :backspace) . :rubout-word)
    ((nil :control :t) . :transpose-characters) ((nil :control :r) . :transpose-words)
    ((nil :control :prior) . :start-page) ((nil :control :next) . :end-page)
    ((nil :alt :prior) . :start-section) ((nil :alt :next) . :end-section)
    ((nil :control :=) . :show-position) ((nil :help) . :editor-help) ((nil :f1) . :editor-help)
    ((nil :f5) . :redisplay) ((nil :control :f5) . :recenter) ((nil :insert) . :toggle-overwrite)
    ((nil :control :|)|) . :forward-list) ((nil :control :|(|) . :backward-list)
    ((nil :control :+) . :up-list) ((nil :control :_) . :down-list)
    ((nil :control :u) . :uppercase-region) ((nil :control :l) . :lowercase-region)
    ((nil :control :k) . :capitalize-word) ((nil :control :i) . :insert-tab)
    ((nil :control :n) . :new-file) ((nil :control :o) . :open-file)
    ((nil :control :s) . :save-file) ((nil :control :shift :s) . :save-file-as)
    ((nil :control :w) . :close-buffer)
    ((nil :control :b) . :switch-buffer) ((nil :control :g) . :go-to-line)
    ((nil :alt :f10) . :switch-recent-buffer) ((nil :control :f10) . :switch-buffer)
    ((nil :control :h) . :replace-all) ((nil :control :f) . :find-next)
    ((nil :control :shift :f) . :find-previous) ((nil :control :f3) . :query-replace)
    ((nil :f3) . :find) ((nil :shift :f3) . :find-next)
    ((nil :escape) . :cancel))))

(register-command-set :windows *windows-bindings*)

;/ The standard command set

; The standalone policy uses Windows editing keys by default. Keep the
; standard command set independently selectable for applications.
(register-command-set :standard
                      (append '(((nil :control :q) . :exit-editor)
                                ((nil :control :f) . :find)
                                ((nil :f3) . :find-next) ((nil :shift :f3) . :find-previous))
                              *windows-bindings*))
