;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ 'present' and friends

(export '(present sheet-present))

;; A recording medium supplies the target; X,Y locate the text baseline.
;; The original VIEW/FOR-CONTEXT-TYPE arguments and the early CL X/Y/TEXT
;; extension share one keyword path.  For source compatibility SHEET-PRESENT
;; also accepts VIEW as its fourth positional argument.
(defgeneric sheet-present (sheet object type &rest options)
  (:documentation "Canonical protocol: (SHEET-PRESENT SHEET OBJECT TYPE
                   &KEY VIEW FOR-CONTEXT-TYPE X Y TEXT).
For compatibility, a non-keyword fourth argument is interpreted as VIEW.  All
methods return the presentation record."))

(defgeneric present (object type sheet &rest options)
  (:documentation "(PRESENT OBJECT TYPE SHEET &KEY VIEW FOR-CONTEXT-TYPE X Y TEXT)
records OBJECT and returns its record.  X and Y default to zero and TEXT defaults
according to TYPE.  This preserves the original view/context protocol and the
existing point-drawing extension without a second incompatible lambda list."))
(defmethod present (object type sheet &rest options)
  (funcall ;---*** Massage arguments...
   #'apply #'sheet-present sheet object type options))

(defun canonical-present-options (options)
  (if (and options (not (keywordp (first options))))
      (list* :view (first options) (rest options))
      options))

(defmethod sheet-present ((medium recording-medium) object type &rest options)
  (apply #'do-present object type medium (canonical-present-options options)))
(defmethod sheet-present ((sheet presentation-sheet) object type &rest options)
  (apply #'do-present object type sheet (canonical-present-options options)))

(defmethod do-present (object type sheet &rest options)
  (let ((x (or (getf options :x) 0))
        (y (or (getf options :y) 0))
        (text (getf options :text (princ-to-string object)))
        (view (getf options :view))
        (context-type (getf options :for-context-type)))
    (do-with-output-as-presentation
     sheet object type
     (lambda (target) (draw-text target text x y))
     :view view :for-context-type context-type)))

(macrolet ((standard-printers (&rest clauses)
             `(progn
                ,@(loop for (type printer) in clauses collect
                        `(defmethod do-present (object (type (eql ',type)) sheet &rest options)
                          (if (loop for tail on options by #'cddr
                                    thereis (eq (car tail) :text))
                              (call-next-method)
                              (apply #'call-next-method object type sheet
                                     (list* :text ,printer options))))))))
  (standard-printers
   (real (princ-to-string object))
   (integer (princ-to-string object))
   (float (princ-to-string object))
   (string object)
   (keyword (symbol-name object))
   (boolean (if object "true" "false"))
   (sequence (princ-to-string object))))
