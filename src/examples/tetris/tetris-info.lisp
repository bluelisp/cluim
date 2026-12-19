;;; Module:    tetris
;;; Synopsis:  DUIM implementation of the game Tetris
;;; Author:    Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $application-name "Tetris" (declare (dylan-type $application-name <byte-string>)))
(defconstant $application-major-version "1" (declare (dylan-type $application-major-version <byte-string>)))
(defconstant $application-minor-version "0" (declare (dylan-type $application-minor-version <byte-string>)))

(defmethod application-full-name () (declare (dylan-results (full-name <byte-string>)))
  (concatenate $application-name " Version "
              $application-major-version "."
              $application-minor-version))

