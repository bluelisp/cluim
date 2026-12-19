;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Macros that are best defined early on

;/ Medium binding macros

; Allocates a medium, and attaches it to the sheet
(define-macro with-sheet-medium
  (dylan-brace (with-sheet-medium ? (equal medium:name ?) sheet:expression ? : body))
    => (dylan-brace (progn
           (let ((with-sheet-medium-body (lambda (? medium) ? body))))
           (do-with-sheet-medium ? sheet with-sheet-medium-body))))

; Allocates a temporary medium, and attaches it to the sheet
(define-macro with-temporary-medium
  (dylan-brace (with-temporary-medium ? (equal medium:name ?) sheet:expression ? : body))
    => (dylan-brace (progn
           (let ((_sheet ?))) sheet
           (let ((? nil))) (equal medium (allocate-medium (port _sheet) _sheet))
           (block
             ? body
           (dylan-cleanup
             (deallocate-medium (port _sheet) ? medium))))))


;/ Drawing state macros

(define-macro with-drawing-options
  (dylan-brace (with-drawing-options ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-drawing-options-body (lambda () ? body))))
           (do-with-drawing-options ? medium with-drawing-options-body ? options))))

(define-macro with-pen
  (dylan-brace (with-pen ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-pen-body (lambda () ? body))))
           (let ((_pen (make <pen> ? options))))
           (do-with-drawing-options ? medium with-pen-body :pen _pen))))

(define-macro with-brush
  (dylan-brace (with-brush ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-brush-body (lambda () ? body))))
           (let ((_brush (make <brush> ? options))))
           (do-with-drawing-options ? medium with-brush-body :brush _brush))))

(define-macro with-text-style
  (dylan-brace (with-text-style ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-text-style-body (lambda () ? body))))
           (let ((_text-style (make <text-style> ? options))))
           (do-with-text-style ? medium with-text-style-body _text-style))))


(define-macro with-atomic-redisplay
  (dylan-brace (with-atomic-redisplay ? sheet:name ? : body))
    => (dylan-brace (progn
           (let ((with-atomic-redisplay-body (lambda (? sheet) ? body))))
           (do-with-atomic-redisplay ? sheet with-atomic-redisplay-body))))


;/ Medium transform hacking

(define-macro with-transform
  (dylan-brace (with-transform ? medium:name ? transform:expression ? : body))
    => (dylan-brace (progn
           (let ((with-transform-body (lambda () ? body))))
           (do-with-transform ? medium with-transform-body ? transform))))

(define-macro with-translation
  (dylan-brace (with-translation ? medium:name ? dx:expression ? dy:expression
      ? : body))
    => (dylan-brace (with-transform ? medium (make-translation-transform ? dx ? dy)
           ? body)))

(define-macro with-rotation
  (dylan-brace (with-rotation ? medium:name ? angle:expression &key ? x:expression ? y:expression
      ? : body))
    => (dylan-brace (with-transform ? medium (make-rotation-transform ? angle :origin-x ? x :origin-y ? y)
           ? body))
  (dylan-brace (with-rotation ? medium:name ? angle:expression
      ? : body))
    => (dylan-brace (with-transform ? medium (make-rotation-transform ? angle)
           ? body)))

(define-macro with-scaling
  (dylan-brace (with-scaling ? medium:name ? sx:expression ? sy:expression
      ? : body))
    => (dylan-brace (with-transform ? medium (make-scaling-transform ? sx ? sy)
           ? body)))

(define-macro with-identity-transform
  (dylan-brace (with-identity-transform ? medium:name ? : body))
    => (dylan-brace (dynamic-bind (equal (medium-transform ? medium) $identity-transform)
           ? body)))


(define-macro with-clipping-region
  (dylan-brace (with-clipping-region ? medium:name ? region:expression ? : body))
    => (dylan-brace (dynamic-bind (equal (medium-clipping-region ? medium) ?) region
           ? body)))


;/ Frame managers

(define-macro with-frame-manager
  (dylan-brace (with-frame-manager ? framem:expression ? : body))
    => (dylan-brace (dynamic-bind (equal *current-frame-manager* ?) framem
           ? body)))
