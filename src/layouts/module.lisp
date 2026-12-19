;;; Module:       Dylan-User
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(publish-interface
 '(;--- Try to make some DUIM-Sheets forward references less visible
   relayout-children
   relayout-parent

   ; Space requirements
   +fill+
   space-requirement
   space-requirement-components
   space-requirement-height
   space-requirement-max-height
   space-requirement-max-width
   space-requirement-min-height
   space-requirement-min-width
   space-requirement-width
   space-requirement-p

   ; General panes
   basic-composite-pane
   drawing-pane
   layout
   leaf-pane
   multiple-child-composite-pane
   null-pane
   simple-pane
   single-child-composite-pane
   top-level-sheet
   layout-p
   pane-display-function
   sheet-container
   sheet-container-region

   ; Layout
   column-layout
   fixed-layout
   grid-layout
   pinboard-layout
   row-layout
   stack-layout
   table-layout
   allocate-space do-allocate-space
   compose-space do-compose-space
   horizontally
   stack-layout-mapped-page
   table-contents
   tabling
   vertically

   ; Panes
   basic-user-pane
   current-pane
   define-pane
   pane-layout

   ;--- Needed until macro hygiene works...
   *current-pane*)
 :cluim :cluim.layouts :cluim.layouts-internals)

(publish-interface
        '(; Space requirements
          space-requirement+ space-requirement+*
          space-requirement-combine

          ; Layout
          box-layout-pane
          cached-space-requirement-mixin
          client-overridability-mixin
          column-layout-pane
          composite-layout-mixin
          fixed-layout-pane
          grid-layout-pane
          horizontal-layout-mixin
          horizontal-position
          layout-border-mixin
          layout-mixin
          layout-pane
          leaf-layout-mixin
          multiple-child-wrapping-pane
          pane-display-function-mixin
          pinboard-layout-pane
          row-layout-pane
          single-child-wrapping-pane
          space-requirement-mixin
          stack-layout-pane
          table-layout-pane
          vertical-layout-mixin
          vertical-position
          wrapping-layout-mixin
          x-alignment
          y-alignment
          box-pane-allocate-space
          box-pane-compose-space
          compose-space-for-items
          constrain-size
          default-space-requirement
          invalidate-space-requirements
          layout-border
          layout-x-alignment
          layout-x-ratios
          layout-x-spacing
          layout-y-alignment
          layout-y-ratios
          layout-y-spacing
          pane-space-requirement
          reset-space-requirement)
 :cluim.internals :cluim.layouts-internals)
