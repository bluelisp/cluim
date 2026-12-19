;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ 'present' and friends

(defgeneric sheet-present
    ((sheet <sheet>) object (type <type>) (view <view>)
     &key for-context-type))
 (=> record)

(defun present
    (object (type <type>) (sheet <sheet>)
     &key (view (false-or <view>) nil)
          for-context-type)
 (declare (dylan-results record))
  (funcall ;---*** Massage arguments...
  sheet-present sheet object type view
                :for-context-type for-context-type))

(defmethod sheet-present
    ((sheet <presentation-sheet>) object (type <type>) (view <view>)
     &key for-context-type)
 (declare (dylan-results record)))
