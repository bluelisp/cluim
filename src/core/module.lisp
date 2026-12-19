;;; Module:       Dylan-User
;;; Synopsis:     DUIM core
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; The DUIM API library, exports all core API functionality
(defpackage #:cluim
  ; Use all the API modules, exporting their contents
  (:use #:cl)
  (:nicknames #:duim)
  (:export #:port #:medium #:*port* #:*default-port-class*
           #:run-frame #:close-frame #:frame-running-p #:repaint-sheet #:repaint
           #:simple-frame #:frame-title #:frame-width #:frame-height
           #:frame-layout #:frame-port #:start-frame #:exit-frame
           #:sheet #:sheet-frame #:sheet-parent #:sheet-children #:sheet-bounds
           #:relayout-frame #:sheet-to-window #:window-to-sheet
           #:compose-space #:allocate-space #:column-layout #:drawing-pane
           #:gadget #:label #:push-button #:gadget-label #:activate-gadget
           #:paint-sheet #:draw-text #:draw-line #:draw-rectangle))

; An implementor's library, exports all internal functionality
(defpackage #:cluim.internals
  ; Use all the internal modules, exporting their contents
  (:use #:cl #:cluim)
  (:nicknames #:duim-internals))
