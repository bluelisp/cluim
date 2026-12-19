;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Presentation type translators macros

(define-macro presentation-translator-definer)

(define-macro presentation-action-definer)

(define-macro command-translator-definer)


(define-macro drag-and-drop-translator-definer)


;/ Basic global presentation translators

(define-presentation-translator identity-translator
    object :: <object> , &key presentation (funcall (=> <bottom>)
    :command-table xxx
     :tester identity-translator-applicable?
     :tester-definitive t
     :documentation xxx
     :gesture xxx)
  (values object (presentation-type presentation)))

(defun identity-translator-applicable? (presentation context-type))


(define-presentation-action presentation-menu-action
    object :: <object> , &key presentation , frame , sheet , x , y (funcall (=> <bottom>)
    :command-table xxx
     :documentation "Menu"
     :gesture xxx)
  (call-presentation-menu presentation *input-context* frame
                         :sheet sheet :x x :y y
                         :for-menu? t
end presentation-action presentation-menu-action

define (local-method call-presentation-menu
    (presentation input-context (frame <frame>)
     &key sheet x y for-menu? label))))

