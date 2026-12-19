;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Images

(define-protocol <<image-protocol>>
  getter (image-width
    image :: <image>) (=> width :: <integer>)
  getter (image-height
    image :: <image>) (=> height :: <integer>)
  getter (image-depth
    image :: <image>) (=> depth :: <integer>)
  ; Reading and writing images
  function (read-image
    locator &key image-type &allow-other-keys) (=> image :: (false-or <image>))
  function (read-image-as
    class :: <class> locator image-type &key &allow-other-keys)
 (=> image :: (false-or <image>))
  function (write-image
    image :: <image> locator) (=>)
  ; Image conversion
  function (convert-image
    image :: <image> image-type) (=> image :: <image>)
  function (image-convertible?
    image :: <image> image-type) (=> true? :: <boolean>))


;/ Stencils

(defconstant $stencil-colors (vector $background $foreground) (declare (dylan-type $stencil-colors <simple-object-vector>)))

; A stencil is just a bitmap of the foreground and background colors
(defclass <stencil> (<image>) ((dylan-slot
  sealed constant slot %array :: <array> ,
    :required-init-keyword :array) (dylan-slot
  sealed slot %transform = nil ,
    :init-keyword :transform)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<stencil>))
(define-domain initialize sealed <stencil>)

(define-protocol-predicate stencil)

(defmethod make-stencil
    ((array <array>)) (declare (dylan-results (stencil <stencil>)))
  (make <stencil> :array array))

(defmethod make-stencil
    ((sequence <sequence>)) (declare (dylan-results (stencil <stencil>)))
  (let ((array (make-array-from-contents sequence))))
  (make <stencil> :array array))

(define-macro stencil-definer
  (dylan-brace define stencil ? : name ? array:* end)
    => (dylan-brace define constant ? name :: (equal <stencil> (make-stencil (list ? array))))
 :array
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? row:* ...) => (dylan-brace (list ? row) ...)
 :row
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? cell:* ...) => (dylan-brace ? cell ...))

(defmethod box-edges
    ((stencil <stencil>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values 0 0 (dimension (%array stencil) 1) (dimension (%array stencil) 0)))

(defmethod image-width ((stencil <stencil>)) (declare (dylan-results (width <integer>)))
  (dimension (%array stencil) 1))

(defmethod image-height ((stencil <stencil>)) (declare (dylan-results (width <integer>)))
  (dimension (%array stencil) 0))

(defmethod decode-pattern ((stencil <stencil>)) (declare (dylan-results array colors transform))
  (values (%array stencil) $stencil-colors (%transform stencil)))

(defmethod transform-image
    ((transform <transform>) (stencil <stencil>)) (declare (dylan-results (stencil <stencil>)))
  (cond ((identity-transform? transform)
    stencil)
  (t
    (make <stencil>
         :array (%array stencil)
         :transform transform))))


;/ Patterns

; A pattern is a portable bitmap of arbitrary colors
(defclass <pattern> (<stencil>) ((dylan-slot
  sealed constant slot %colors :: <vector> ,
    :required-init-keyword :colors)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<pattern>))
(define-domain initialize sealed <pattern>)

(define-protocol-predicate pattern)

(defmethod make-pattern
    ((array <array>) colors) (declare (dylan-results (pattern <pattern>)))
  (make <pattern>
       :array array
       :colors (as <simple-vector> colors)))

(defmethod make-pattern
    ((sequence <sequence>) colors) (declare (dylan-results (pattern <pattern>)))
  (let ((array (make-array-from-contents sequence))))
  (make <pattern>
       :array array
       :colors (as <simple-vector> colors)))

(define-macro pattern-definer
  (dylan-brace define pattern ? : (name ? colors:expression) ? array:* end)
    => (dylan-brace define constant ? name :: (equal <pattern> (make-pattern (list ? array) ? colors)))
 :array
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? row:* ...) => (dylan-brace (list ? row) ...)
 :row
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? cell:* ...) => (dylan-brace ? cell ...))

(defmethod decode-pattern
    ((pattern <pattern>)) (declare (dylan-results array colors transform))
  (values (%array pattern) (%colors pattern) (%transform pattern)))

(defmethod transform-image
    ((transform <transform>) (pattern <pattern>)) (declare (dylan-results (pattern <pattern>)))
  (cond ((identity-transform? transform)
    pattern)
  (t
    (make <pattern>
         :array (%array pattern) :colors (%colors pattern)
         :transform transform))))


;/ Images

(defmethod read-image
    (locator &rest keys &key image-type &allow-other-keys)
 (declare (dylan-results (image (false-or <image>))))
  (dynamic-extent keys)
  ; The idea is that back ends have methods that '==' specialize
  ; on the image type, and create various subclasses of <image>
  (with-keywords-removed (equal keys keys) (vector :image-type)
    (apply read-image-as <pattern> locator image-type keys)))
