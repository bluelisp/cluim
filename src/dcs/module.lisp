;;; Module:       Dylan-User
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(publish-interface
 '(
  ; Colors
         +background+
         +black+
         +blue+
         +cyan+
         +foreground+
         +green+
         +magenta+
         +red+
         +white+
         +yellow+
         color
         contrasting-color
         make-color rgb-color color-equal color-opacity color-pixel
         color-ihs
         color-luminosity
         color-rgb
         color-p
         contrasting-colors-limit
         make-contrasting-colors
         make-gray-color
         make-ihs-color
         make-rgb-color

  ; Palettes
         color-not-found
         palette-full
         palette
         add-colors
         color-palette-p
         dynamic-palette-p
         find-color
         make-palette
         palette-p
         remove-colors

  ; Dynamic and layered colors
         dynamic-color
         dynamic-color-color
         make-dynamic-color

  ; Images, patterns, and stencils
         image
         ink
         pattern
         stencil
         convert-image
         image-convertible-p
         image-depth
         image-height
         image-width
         image-p
         ink-p
         make-pattern
         make-stencil
         pattern-p
         define-pattern
         read-image read-image-as
         stencil-p
         define-stencil
         transform-image
         write-image

  ; Pens
         pen
         +solid-pen+
         +dashed-pen+
         +dotted-pen+
         +dash-dot-pen+
         +dash-dot-dot-pen+
         contrasting-dash-patterns-limit
         make-contrasting-dash-patterns
         pen-cap-shape
         pen-dashes
         pen-joint-shape
         pen-units
         make-pen pen-equal
         pen-width
         pen-p

  ; Brushes
         brush
         +boole-clr+ +boole-set+ +boole-1+ +boole-2+
         +boole-c1+ +boole-c2+ +boole-and+ +boole-ior+
         +boole-xor+ +boole-eqv+ +boole-nand+ +boole-nor+
         +boole-andc1+ +boole-andc2+ +boole-orc1+ +boole-orc2+
         make-stipple define-stipple decode-pattern
         +horizontal-hatch+ +vertical-hatch+ +cross-hatch+
         +diagonal-hatch-down+ +diagonal-hatch-up+
         +bricks-stipple+ +tiles-stipple+
         +parquet-stipple+ +hearts-stipple+
         +xor-brush+
         brush-background
         brush-fill-rule
         brush-fill-style
         brush-foreground
         brush-mode
         brush-stipple
         brush-stretch-mode
         brush-tile
         brush-ts-x
         brush-ts-y
         make-brush brush-equal
         brush-p

  ; Text styles
         text-style
         device-font
         fully-merged-text-style-p
         make-device-font
         make-text-style
         merge-text-styles
         text-style-components
         text-style-family
         text-style-name
         text-style-size
         text-style-slant
         text-style-strikeout-p
         text-style-underline-p
         text-style-weight
         text-style-equal
         text-style-p

  ; Style descriptors
         make-style-descriptor
         style-descriptor
         default-background
         default-foreground
         +default-foreground+ +default-background+ +default-text-style+
         default-text-style)
 :cluim :cluim.dcs :cluim.dcs-internals)

(publish-interface
 '(
  ; Colors
         rgb-color
         +default-foreground+
         +default-background+
         contrasting-color-index
         contrasting-color->color

  ; Palettes
         basic-palette
         do-add-colors
         allocate-color
         deallocate-color
         do-remove-colors
         update-palette-entry
         update-palette-entries

  ; Dynamic and layered colors
         dynamic-color-palettes
         layered-color layered-color-color layered-color-set with-delayed-recoloring
         make-layered-color-set

  ; Pens
         standard-pen

  ; Brushes
         standard-brush
         make-stipple
         define-stipple

  ; Images, patterns, and stencils
         background
         foreground
         decode-pattern

  ; Text styles
         standard-text-style
         +default-text-style+
         +null-text-style+
         +standard-character-set+
         +undefined-text-style+
         device-font-font
         device-font-port
         text-style-face-code)
 :cluim.internals :cluim.dcs-internals)
