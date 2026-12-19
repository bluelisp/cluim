;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Number printing

(defconstant $hex-prefix "0x")

(defmethod number-to-hex-string
    ((integer <integer>)) (declare (dylan-results (string <string>)))
  (concatenate $hex-prefix (integer-to-string integer :base 16 :size 8)))

(defmethod number-to-hex-string
    ((machine-word <machine-word>)) (declare (dylan-results (string <string>)))
  (machine-word-to-string machine-word :prefix $hex-prefix))


;/ Flag handling

(defmethod flag-set?
    (mask value) (declare (dylan-modifiers inline)) (declare (dylan-results (set? <boolean>)))
  (equal (%logand mask value) mask))
