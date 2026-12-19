;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Protocols

; Given a name, defines an abstract class (no slots, but may have methods
; that are implemented purely by calling functions in the advertised protocol),
; and the predicates.  For example, 'define protocol-class sheet (<object>) end'
; creates the class <sheet>, the generic function 'sheet?', and two methods for
; 'sheet?', one on <sheet> and one on <object>.
(define-macro protocol-class-definer
  (dylan-brace define protocol-class ? : (name ? supers:*) ? slots:* end)
    => (dylan-brace define open abstract class "<" ## ? name ## (funcall ">" ? supers)
           ? slots
         end class
         define protocol-predicate ? name)
 :slots
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot:* ...) => (dylan-brace ? slot ...)
 :slot
  (dylan-brace virtual slot ? : variable &rest ? options:expression)
    => (dylan-brace virtual slot ? variable ? options))

(define-macro protocol-predicate-definer
  (dylan-brace define protocol-predicate ? : name)
    => (dylan-brace define open generic ? name ## (=> (funcall "?" x) (values true? :: <boolean>))
         define (local-method ? (name) ## (funcall "?" x :: "<" ## ? name ## ">") (=> true? :: <boolean>) t)
         define (local-method ? (name) ## (funcall "?" x :: <object>) (=> true? :: <boolean>) nil)))

(define-macro protocol-definer
  ;--- We don't use the name or supers yet...
  (dylan-brace define protocol ? : (name ? supers:*) ? slots-and-generics:* end)
    => (dylan-brace ? slots-and-generics)
 :slots-and-generics
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot-or-generic:* ...)
    => (dylan-brace ? slot-or-generic ...)
 :slot-or-generic
  (dylan-brace getter ? getter-name:name ? (=> getter-arglist:* ?) values:*)
    => (dylan-brace define open generic ? getter-name ? (=> getter-arglist ?) values)
  (dylan-brace getter ? getter-name:name ? getter-arglist:*)
    => (dylan-brace define open generic ? getter-name ? getter-arglist)
  (dylan-brace setter ? setter-name:name ? (=> setter-arglist:* ?) values:*)
    => (dylan-brace define open generic ? setter-name ? (=> setter-arglist ?) values)
  (dylan-brace setter ? setter-name:name ? setter-arglist:*)
    => (dylan-brace define open generic ? setter-name ? setter-arglist)
  (dylan-brace function ? function-name:name ? (=> function-arglist:* ?) values:*)
    => (dylan-brace define open generic ? function-name ? (=> function-arglist ?) values)
  (dylan-brace function ? function-name:name ? function-arglist:*)
    => (dylan-brace define open generic ? function-name ? function-arglist))
