;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Drawing context protocol classes

(define-protocol-class ink <object>)

(define-protocol-class color <ink>)

; Subclasses might be <gif-image>, <xbm-image>, and so forth
(define-protocol-class image <ink>)

(define-protocol-class palette <object>)

(define-protocol-class pen <object>)

(define-protocol-class brush <object>)

(define-protocol-class text-style <object>)
