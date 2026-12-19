;;; Module:       Dylan-User
;;; Synopsis:     Standalone wrapper for DUIM-Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND


;; The optional network and SMTP imports below described the Dylan mail hook.
  ;---*** For the mail sending hack
  ; use network;
  ; use smtp-client;

  ;---*** For the mail sending hack
  ; use sockets;
  ; use smtp-client;

(defpackage #:cluim.standalone-deuce
  ; Random DUIM clashes
  ; Deuce window protocol
  (:use #:cl #:cluim #:cluim.deuce #:cluim.editor)
  (:export #:deuce-frame #:make-deuce-frame #:start-deuce))
