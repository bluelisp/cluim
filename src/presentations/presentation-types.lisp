;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation types

(export '(do-accept do-present do-describe do-highlight do-position-test
          describe-presentation describe-presentation-type highlight-presentation
          presentation-typep presentation-subtype-p enumeration subset))

(defgeneric do-accept (type sheet &rest options)
  (:documentation "Implement acceptance of the Common Lisp presentation TYPE.
OPTIONS are keyword arguments.  Point selection uses :X, :Y and :POINT-P;
interactive selection additionally uses :VIEW, :DEFAULT, :DEFAULT-TYPE,
:PROVIDE-DEFAULT, :PROMPT and :PROMPT-MODE.  Return exactly the selected object
and its actual type.  Specialize TYPE with an EQL specializer for named types;
compound specifiers can be dispatched with a CONS specializer."))
(defgeneric do-present (object type sheet &rest options)
  (:documentation "Print and record OBJECT as TYPE on SHEET and return its record.
OPTIONS include :VIEW, :FOR-CONTEXT-TYPE, :X, :Y and :TEXT.  Named presentation
types use an EQL specializer on TYPE; compound specifiers use CONS."))
(defgeneric do-describe (object type sheet &key view)
  (:documentation "Return a human-readable description of OBJECT as TYPE."))
(defgeneric do-highlight (type record sheet state)
  (:documentation "Change RECORD's highlighting to :HIGHLIGHT or :UNHIGHLIGHT."))
(defgeneric do-position-test (type record x y &key medium transform clip)
  (:documentation "Test device coordinates against RECORD's visible drawing."))

(defun command-presentation-object-p (object)
  "True for every command oid accepted by EXECUTE-COMMAND-TYPE."
  (or (typep object 'command)
      (functionp object)
      (typep object 'class)
      (and (symbolp object)
           (let ((class (find-class object nil)))
             (and class (nth-value 0 (subtypep class 'command)))))
      (and (consp object)
           (let ((head (car object)))
             (or (typep head 'class)
                 (and (symbolp head)
                      (let ((class (find-class head nil)))
                        (and class (nth-value 0 (subtypep class 'command))))))))))

(defun presentation-typep (object type)
  "TYPEP with presentation command oids and the ENUMERATION/SUBSET extensions.
ENUMERATION is exactly CL:MEMBER.  A SUBSET value is a proper list whose elements
are all members of the specified choices; duplicate elements are permitted."
  (cond ((eq type 'command) (command-presentation-object-p object))
        ((and (consp type) (eq (car type) 'enumeration))
         (member object (cdr type) :test #'equal))
        ((and (consp type) (eq (car type) 'subset))
         (and (or (null object)
                  (handler-case (list-length object) (type-error () nil)))
              (every (lambda (element)
                       (member element (cdr type) :test #'equal))
                     object)))
        (t (typep object type))))

(defun presentation-subtype-p (type supertype)
  "A reliable predicate, returning false when SUBTYPEP cannot decide."
  (or (equal type supertype)
      (eq supertype t)
      (and (eq type 'command) (eq supertype 'command))
      (multiple-value-bind (subtype certain-p)
          (subtypep type supertype)
        (and certain-p subtype))))

(deftype enumeration (&rest choices)
  "A presentation-friendly alias for the standard MEMBER type specifier."
  `(member ,@choices))

(deftype subset (&rest choices)
  "The raw CL type is LIST; PRESENTATION-TYPEP additionally checks CHOICES."
  (declare (ignore choices))
  'list)


(defgeneric describe-presentation (object type sheet &key view))
(defmethod describe-presentation (object type sheet &key view)
  (do-describe object type sheet :view view))

(defgeneric describe-presentation-type (type sheet &key view))
(defmethod describe-presentation-type (type sheet &key view)
  (do-describe nil type sheet :view view))

(defmethod do-describe (object type sheet &key view)
  (declare (ignore sheet view))
  (if object (format nil "~S (of type ~S)" object type)
      (format nil "an object of type ~S" type)))

(defgeneric highlight-presentation (record sheet state))
(defmethod highlight-presentation ((record abstract-presentation-record) sheet state)
  (unless (member state '(:highlight :unhighlight))
    (error "Unknown presentation highlighting state ~S." state))
  (do-highlight (presentation-type record) record sheet state))

(defmethod do-highlight (type record sheet state)
  (declare (ignore type))
  ;; The recording protocol is deliberately the only primitive needed here.
  ;; Headless recording media have no display, so highlighting is a state change
  ;; only; native sheets use HIGHLIGHT-OUTPUT-RECORD.
  (when (typep sheet 'abstract-sheet)
    (highlight-output-record record sheet state))
  record)

(defmethod do-position-test (type record x y
                             &key medium (transform +identity-transform+) clip)
  (declare (ignore type))
  (not (null (hit-test-output-record record x y :medium medium
                                     :transform transform :clip clip))))


;/ Standard types

;; These are Common Lisp type specifiers, not a parallel presentation-class
;; hierarchy.  Limited integers and floats use (INTEGER low high) and
;; (FLOAT low high), respectively.  ENUMERATION aliases MEMBER; SUBSET extends
;; list membership checking through PRESENTATION-TYPEP.
;;
;; <real>
;;   <integer>
;;     (limited <integer>)
;;   <float>
;;
;; <string>
;;
;; <keyword>
;;
;; <boolean>
;;
;; <sequence>
;;   <enumeration>
;;
;; <member>
;; <subset>

(macrolet ((descriptions (&rest clauses)
             `(progn
                ,@(loop for (type description) in clauses collect
                        `(defmethod do-describe (object (type (eql ',type)) sheet &key view)
                           (declare (ignore sheet view))
                           (if object (format nil "~S (~A)" object ,description)
                               ,description))))))
  (descriptions
   (real "a real number")
   (integer "an integer")
   (float "a floating-point number")
   (string "a string")
   (keyword "a keyword")
   (boolean "a boolean")
   (sequence "a sequence")))

(defmethod do-describe (object (type cons) sheet &key view)
  (declare (ignore object sheet view))
  (case (car type)
    ((integer float) (format nil "~A in the range ~S"
                             (if (eq (car type) 'integer) "an integer" "a float")
                             (cdr type)))
    ((member enumeration) (format nil "one of ~{~S~^, ~}" (cdr type)))
    (subset (format nil "a subset of ~{~S~^, ~}" (cdr type)))
    (otherwise (format nil "an object of type ~S" type))))
