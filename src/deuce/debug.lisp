;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Debugging functions

(defmethod print-display-lines
    ((window <basic-window>)) (declare (dylan-results))
  (with-editor-state-bound (equal buffer window)
    (local (local-method trim-line ((line <line>)) (declare (dylan-results))
            (cond ((text-line? line)
              (let ((contents (line-contents line))))
              (let ((length (line-length line))))
              (copy-sequence contents :start 0 :end (min 20 length)))
            (t
              "(no contents)"))))
    (let ((lines (window-display-lines window))))
    (let ((n-lines (window-n-display-lines window))))
    (format-out "
active lines %d, total lines %d"
               n-lines (size lines))
    (let ((initial-line (window-initial-line window))))
    (let ((initial-n (window-line-number window))))
    (format-out "
initial line %d (computed %d), contents %="
               initial-n (bp->line-index (line-start initial-line) :skip-test nil)
               (trim-line initial-line))
    (loop for i :: <integer> from 0 below n-lines do
      (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
      (let ((line (display-line-line dline))))
      (let ((line-n (bp->line-index (line-start line) :skip-test nil))))
      (let ((dtick (display-line-tick dline))))
      (let ((mtick (line-modification-tick line))))
      (let ((x 0)))
      (let ((y (display-line-y dline))))
      (let ((width (display-line-width dline))))
      (let ((height (display-line-height dline))))
      (format-out "
  dline %d, line %d, dtick %d, mtick %d, (%d,%d), %dX%d, contents %="
                 i line-n dtick mtick x y width height (trim-line line))
      (let ((mstart (display-line-mark-start dline))))
      (let ((mend (display-line-mark-end dline))))
      (let ((mx (display-line-mark-x dline))))
      (let ((mw (display-line-mark-width dline))))
      ;--- Print these if they're useful
    )
    (format-out "
")))
