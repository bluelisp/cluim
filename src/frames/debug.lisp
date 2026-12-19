;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sheet debugging

(defgeneric print-sheet-layout (sheet &key &allow-other-keys)) (=>)

(defmethod print-sheet-layout
    ((sheet <sheet>) &key (indentation "")) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (sheet-edges sheet))
  (format-out "
%s%=: %dx%d at %d,%d %s"
             indentation sheet (- right left) (- bottom top) left top
             (dylan-case
               (sheet-withdrawn? sheet) => "[withdrawn]"
               (sheet-mapped? sheet) => "[mapped]"
               otherwise => "[unmapped]"))
  (do (rcurry print-sheet-layout :indentation (concatenate indentation "  "))
     (sheet-children sheet)))

(defmethod print-sheet-layout
    ((frame <frame>) &rest args &key) (declare (dylan-results))
  (dynamic-extent args)
  (apply print-sheet-layout (top-level-sheet frame) args))
