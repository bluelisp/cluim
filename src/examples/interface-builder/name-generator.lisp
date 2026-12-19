;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Name generator

(defclass <name-generator> (<object>) ((dylan-slot
  slot %table :: <table> = make (<table>)) (dylan-slot
  slot name-separator :: <character> = #\- ,
    :init-keyword :name-separator)))

(defmethod make-nth-name
    ((generator <name-generator>) (name <string>) (number <integer>))
 (declare (dylan-results (nth-name <string>)))
  (let ((separator (name-separator generator))))
  (format-to-string "%s%s%d"
                   name
                   separator
                   number))

(defmethod generate-next-name
    ((generator <name-generator>) (name <string>)
     &key remove-number?)
 (declare (dylan-results (next-name <string>)))
  (let ((root-name (cond (remove-number?
        (split-name-and-number name (name-separator generator)))
      (t
        name)))))
  (let ((number (+ (last-generated-number generator name) 1))))
  (use-nth-name generator root-name number)
  (make-nth-name generator root-name number))

(defmethod last-generated-number
    ((generator <name-generator>) (name <string>))
 (declare (dylan-results (number (false-or <integer>))))
  (let ((key (as <symbol> name))))
  (element (%table generator) key :default 0))

(defmethod use-nth-name
    ((generator <name-generator>) (name <string>) (number <integer>))
 (declare (dylan-results))
  (let ((key (as <symbol> name))))
  (let ((table (%table generator))))
  (let ((old-number (element table key :default nil))))
  (cond ((or (not old-number) (> number old-number))
    (setf (aref table key) number))))

(defmethod free-nth-name
    ((generator <name-generator>) (name <string>) (number <integer>))
 (declare (dylan-results))
  (let ((key (as <symbol> name))))
  (let ((table (%table generator))))
  (let ((old-number (element table key :default nil))))
  (cond ((and old-number (equal number old-number))
    (setf (aref table key) (- number 1)))))

(defmethod use-name
    ((generator <name-generator>) (name <string>)) (declare (dylan-results))
  (let ((separator (name-separator generator))))
  (multiple-value-bind (key number) (split-name-and-number name separator))
  (use-nth-name generator key number))

(defmethod free-name
    ((generator <name-generator>) (name <string>)) (declare (dylan-results))
  (let ((separator (name-separator generator))))
  (multiple-value-bind (key number) (split-name-and-number name separator))
  (free-nth-name generator key number))

(defmethod split-name-and-number
    ((name <string>) (separator <character>))
 (declare (dylan-results (key <string>) (number (false-or <integer>))))
  (let ((last-separator-position (block return
        (loop for i from size (name) - 1 to 0 do
          (cond ((equal (aref name i) separator)
            (return i))))))))
  (let ((number (cond ((< last-separator-position (- (size name) 1))
         (copy-sequence name :start last-separator-position))))))
  (cond (number
    (values (copy-sequence name :end last-separator-position)
           (as <integer> number)))
  (t
    (values name nil))))
