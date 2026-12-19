;;; Module:       Dylan-User
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

  ; Export useful functionality that DUIM needs from other libraries
(publish-interface '(format gethash remhash getf remf get-internal-real-time
                     internal-time-units-per-second) :cluim.imports)

(publish-interface
 '(
  ; Debug support
  *debug-duim-function*
  duim-debug-message

  ;--- Per-thread (i.e., dynamically bindable) slots
  define-thread-slot

  ;--- A bit more support for threads
  destroy-thread

  ; Floating point constants
  $pi $2pi $pi/2

  ; "Declarations"
  dynamic-extent

  ; Protocol definer
  define-protocol-class
  define-protocol-predicate
  define-protocol protocol-operations

  ; Useful stuff
  inc! dec!
  min! max!
  push! pop!
  swap!
  destructuring-let
  simple-restart-loop
  with-abort-restart
  with-abort-restart-loop
  with-restart
  with-simple-restart
  duim-warn

  ; Characters and strings
  ascii-char-equal ascii-char-less ascii-char-greater
  ascii-string-equal ascii-string-less ascii-string-greater
  ascii-alpha-char-p ascii-digit-char-p ascii-alphanumeric-char-p
  ascii-upper-case-p ascii-lower-case-p
  ascii-graphic-char-p ascii-standard-char-p whitespace-char-p
  ascii-string-capitalize string-capitalize!
  string-pluralize string-a-or-an

  ; Stack allocation
  with-stack-list evacuate-list
  with-stack-object evacuate-object
  with-stack-vector evacuate-vector

  table-entry remove-entry
  string-or-object-table
  sequence-substitute substitute!
  insert-at remove-at
  find-pair
  sequence-position sequence-count
  make-array-from-contents fill-array
  range-check

  ;--- Need a way to cheaply get the current time in microseconds
  internal-real-time-microseconds)
 :cluim.utilities :cluim.internals)

(export 'internal-real-time-microseconds)
