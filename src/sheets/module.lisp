;;; Module:       Dylan-User
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(publish-interface
 '(; Sheets
   abstract-sheet
   sheet
   add-child
   child-containing-position
   children-overlapping-region
   clear-box clear-box*
   destroy-sheet
   do-sheet-children
   do-children-containing-position
   do-children-overlapping-region
   do-sheet-tree
   lower-sheet
   raise-sheet
   remove-child
   replace-child
   sheet-ancestor-p
   sheet-child
   sheet-children
   sheet-cursor
   sheet-event-mask
   sheet-handles-events-p
   sheet-handles-keyboard-p
   sheet-handles-repaint-p
   sheet-help-context
   sheet-help-source
   sheet-mapped-p
   sheet-parent
   sheet-region
   sheet-state
   sheet-transform
   sheet-withdrawn-p
   sheet-p

   ; User-level geometry hacking
   relayout-children                ;--- this should really be in 'duim-layout'
   relayout-parent                ;--- this should really be in 'duim-layout'
   sheet-edges set-sheet-edges
   sheet-position set-sheet-position
   sheet-size set-sheet-size

   ; Mediums and output sheets
   abstract-medium
   medium
   beep
   force-display
   medium-background
   medium-brush
   medium-clipping-region
   medium-default-text-style
   medium-drawable
   medium-foreground
   medium-merged-text-style
   medium-pen
   medium-pixmap
   medium-sheet
   medium-text-style
   medium-transform
   medium-p
   sheet-medium
   synchronize-display
   with-brush
   with-clipping-region
   with-drawing-options do-with-drawing-options
   with-identity-transform
   with-pen
   with-rotation
   with-scaling
   with-sheet-medium do-with-sheet-medium
   with-text-style do-with-text-style
   with-transform do-with-transform
   with-translation

   ; Font mapping
   undefined-text-style-mapping
   fixed-width-font-p
   font-ascent
   font-descent
   font-height
   font-width
   font-metrics
   text-size
   text-style-mapping
   text-style-mapping-exists-p

   ; Ports
   abstract-port
   port
   default-port
   destroy-port
   do-ports
   find-port
   get-default-background
   get-default-foreground
   get-default-text-style
   note-port-terminated
   port-modifier-state
   port-name
   port-pointer
   port-server-path
   port-type
   port-p
   restart-port

   ; Displays
   abstract-display
   display
   display-depth
   display-height
   display-mm-height
   display-mm-width
   display-orientation
   display-pixel-height
   display-pixel-width
   display-pixels-per-point
   display-units
   display-width
   display-p
   do-displays
   find-display

   ; Pointers and cursors
   pointer
   cursor
   pointer-button-state
   pointer-cursor
   pointer-grabbed-p
   pointer-position set-pointer-position
   pointer-sheet
   pointer-p
   with-busy-cursor do-with-busy-cursor
   with-pointer-grabbed do-with-pointer-grabbed

   ; Carets
   caret
   caret-position set-caret-position
   caret-sheet
   caret-size set-caret-size
   caret-visible-p
   caret-p
   sheet-caret
   with-caret-hidden
   with-caret-position-saved

   ; Gestures
   +alt-key+
   +control-key+
   +hyper-key+
   +left-button+
   +meta-key+
   +middle-button+
   +modifier-keys+
   +option-key+
   +pointer-buttons+
   +right-button+
   +shift-key+
   +super-key+
   gesture
   keyboard-gesture
   pointer-gesture
   button-index
   button-index-name
   event-matches-gesture-p
   gesture-p
   gesture-character
   gesture-button
   gesture-equal
   gesture-keysym
   gesture-modifier-state
   make-modifier-state
   modifier-key-index
   modifier-key-index-name
   standard-char->keysym

   ; Event model
   event
   event-handler
   event-p
   event-handler-p
   event-handler
   handle-button-event
   handle-event
   handle-repaint
   queue-event
   queue-repaint
   repaint-sheet
   sheet-event-queue
   with-atomic-redisplay do-with-atomic-redisplay

   ; Events and input sheets
   button-press-event
   button-release-event
   device-event
   double-click-event
   frame-event
   input-focus-event
   input-focus-in-event
   input-focus-out-event
   key-press-event
   key-release-event
   keyboard-event
   pointer-boundary-event
   pointer-button-event
   pointer-drag-event
   pointer-enter-event
   pointer-event
   pointer-exit-event
   pointer-motion-event
   port-terminated-event
   sheet-event
   timer-event
   window-configuration-event
   window-event
   window-repaint-event
   boundary-event-kind
   event-button
   event-client
   event-character
   event-frame
   event-key-name
   event-modifier-state event-matches-modifiers-p
   event-pointer
   event-region
   event-sheet
   event-x
   event-y

   ; Clipboards
   clipboard
   add-clipboard-data
   add-clipboard-data-as
   clear-clipboard
   clipboard-p
   clipboard-data-available-p
   clipboard-owner
   clipboard-sheet
   close-clipboard
   get-clipboard-data-as
   open-clipboard
   with-clipboard

   ; Frames
   ;--- These should really be in 'duim-frames'
   abstract-frame
   frame
   current-frame
   *current-frame*                ;--- until macro hygiene works...
   destroy-frame
   frame-p
   frame-input-focus
   frame-cursor-override

   ; Frame managers
   abstract-frame-manager
   frame-manager
   do-frames
   find-frame-manager
   frame-manager-frames
   frame-manager-palette
   frame-manager-p
   make-pane
   with-frame-manager
   *current-frame-manager*        ;--- until macro hygiene works...

   ; Standard dialogs
   notification-style
   notification-exit-style
   choose-color
   choose-directory
   choose-file
   choose-from-dialog
   choose-from-menu
   choose-printer
   choose-text-style
   notify-user

   ; General accessors
   display
   frame-manager
   port
   sheet-frame
   top-level-sheet

   ; Other accessors
   sheet-line-height
   sheet-line-spacing)
 :cluim :cluim.sheets :cluim.sheets-internals)

(publish-interface
        '(; Sheets
          basic-sheet
          multiple-child-mixin
          single-child-mixin
          z-order
          +default-sheet-size+
          bottom-up-iteration-protocol
          do-add-child
          do-destroy-sheet
          do-lower-sheet
          do-raise-sheet
          do-remove-child
          do-replace-child
          do-set-sheet-cursor
          initialize-sheet-geometry
          invalidate-cached-regions invalidate-cached-region
          invalidate-cached-transforms invalidate-cached-transform
          note-child-added
          note-child-removed
          note-region-changed
          note-sheet-attached do-note-sheet-attached
          note-sheet-detached do-note-sheet-detached
          note-sheet-mapped
          note-sheet-unmapped
          note-transform-changed
          repaint-within-parent
          sheet-accepts-focus-p
          sheet-attached-p
          sheet-delta-transform
          sheet-flags
          sheet-input-focus
          sheet-layed-out-p
          sheet-laid-out-to-size-p
          sheet-mirror-accepts-children-p
          sheet-shell
          sheet-tab-stop-p
          top-down-iteration-protocol

          ; User-level geometry hacking
          validate-sheet-size

          ; Mediums and output sheets
          basic-medium
          drawable
          permanent-medium-mixin
          sheet-with-medium-mixin
          shared-medium-mixin
          +medium-brush-cached+
          +medium-font-cached+
          +medium-fully-cached+
          +medium-pen-cached+
          +medium-region-cached+
          allocate-medium
          attach-medium do-attach-medium
          deallocate-medium
          destroy-medium
          detach-medium do-detach-medium
          find-sheet-with-medium
          invalidate-cached-drawing-state
          make-medium
          medium-+y-upward-p
          medium-device-transform
          medium-drawing-state-cache
          sheet-has-medium-p
          with-temporary-medium

          ; Font mapping
          compute-text-adjustment
          do-text-style-mapping
          glyph-for-character
          index-and-character-set
          standardize-text-style
          standardize-text-style-size

          ; Ports
          basic-port
          focus-policy
          *global-lock*
          register-port-class
          class-for-make-port
          note-focus-in note-focus-out
          port-default-background
          port-default-foreground
          port-default-frame-manager
          port-default-palette
          port-default-text-style
          port-displays
          port-display-class
          port-event-thread
          port-frame-managers
          port-focus-policy
          port-font-mapping-cache
          port-font-mapping-table
          port-input-focus
          port-matches-server-path-p
          port-event-processor-type
          port-properties
          port-undefined-text-style
          process-next-event
          with-port-locked

          ; Displays
          basic-display
          standard-display
          attach-sheet
          detach-sheet
          display-matches-characteristics-p
          initialize-display
          with-display-locked

          ; Mirrors
          mirror
          mirrored-sheet-mixin
          sheet-with-resource-mixin
          destroy-mirror
          lower-mirror
          make-mirror do-make-mirror
          map-mirror
          mirror-edges set-mirror-edges
          mirror-origin
          mirror-region
          mirror-sheet
          mirror-visible-p
          mirror-p
          note-mirror-geometry-changed
          raise-mirror
          sheet-device-edges
          sheet-device-parent
          sheet-device-region
          sheet-device-transform
          sheet-direct-mirror
          sheet-mirror
          sheet-native-edges
          sheet-native-region
          sheet-native-transform
          sheet-resource-id
          unmap-mirror
          update-all-mirror-positions
          update-mirror-region
          update-mirror-transform

          ; Pointers and cursors
          standard-pointer
          do-pointer-position do-set-pointer-position
          do-set-pointer-cursor
          grab-pointer ungrab-pointer
          pointer-state-changed-p
          update-pointer-cursor

          ; Carets
          basic-caret
          sheet-with-caret-mixin
          do-set-caret-position
          do-set-caret-size
          do-show-caret do-hide-caret
          make-caret

          ; Gestures
          +altgr-key+
          +bucky-keys+
          +capslock-key+
          modifier-state-matches-gesture-p

          ; Event model
          do-queue-repaint

          ; Events and input sheets
          basic-event
          function-event
          delegate-input-mixin
          immediate-input-mixin
          immediate-repainting-mixin
          null-input-mixin
          null-repainting-mixin
          sheet-with-event-queue-mixin
          sheet-with-repainting-mixin
          standard-input-mixin
          standard-repainting-mixin
          dispatch-event do-dispatch-event
          distribute-event do-distribute-event
          distribute-function-event
          event-pending-p
          event-timestamp
          generate-trigger-event
          peek-event
          port-handles-repaint-p
          read-event
          read-event-no-hang
          unread-event
          wait-for-event

          ; Event queues
          event-queue
          event-queue-clear
          event-queue-empty-p
          event-queue-pop
          event-queue-push
          event-queue-push-last
          event-queue-top
          event-queue-wait

          ; Clipboard
          maybe-clear-clipboard

          ; Frame managers
          basic-frame-manager
          portable-frame-manager
          current-frame-manager
          class-for-make-pane
          destroy-frame-manager
          frame-manager-do-frames
          frame-manager-matches-options-p
          make-frame-manager

          ; Standard dialogs
          do-choose-color
          do-choose-directory
          do-choose-file
          do-choose-from-dialog
          do-choose-from-menu
          do-choose-printer
          do-choose-text-style
          do-notify-user

          ; General accessors
          find-ancestor-of-type

          ;--- Kludge for 'add-child' vs. multiple layouts
          *old-layout*

          ;--- Work around the fact that 'port-setter' is overloaded...
          )
 :cluim.internals :cluim.sheets-internals)
