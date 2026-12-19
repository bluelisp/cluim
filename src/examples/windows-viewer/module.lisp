;;; Module:       dylan-user
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-module windows-viewer
  use common-dylan
  use threads
  use streams
  use format
  use format-out

  use c-ffi
  use win32-common
  use win32-kernel ,
    :exclude (dylan-brace beep
               sleep)
  use win32-user
  use win32-dde ,
    :exclude (dylan-brace $lt-lowest-latency
               $lt-dont-care)

  use duim ,
    :exclude (dylan-brace <point>)

  use windows-hook

  export <windows-viewer> ,
         start-windows-viewer)
