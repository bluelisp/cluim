;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $indentation "  ")
(defconstant $double-indentation (concatenate $indentation $indentation))

(defmethod save-model
    ((model <model-frame>) (code (eql :|duim|))) (declare (dylan-results))
  (with-open-file (equal stream (model-filename model)) :direction :|output|
    (print-header stream model)
    (print-model stream model code)))

(defmethod print-header
    ((stream <stream>) (model <model-frame>)) (declare (dylan-results))
  (format stream "Module: %s

" (model-module-name model)))

(defmethod print-model
    ((stream <stream>) (model <model-frame>) (code (eql :|duim|))) (declare (dylan-results))
  (local (local-method maybe-print-section
            ((model (false-or <model-sheet>)) (section <string>)) (declare (dylan-results))
          (and model (print-duim-model-section stream model section))))
  (let ((name (model-name model))))
  (format stream "define frame <%s> (%s)
" name (model-superclasses model))
  (maybe-print-section (model-menu-bar model) "menu-bar")
  (maybe-print-section (model-tool-bar model) "tool-bar")
  (maybe-print-section (model-layout model) "layout")
  (maybe-print-section (model-status-bar model) "status-bar")
  (format stream "%skeyword title: = %=;
" $indentation (model-title model))
  (format stream "end frame <%s>;

" name))

(defmethod print-duim-model-section
    ((stream <stream>) (model <model-sheet>) (section <string>)) (declare (dylan-results))
  (let ((name (model-name model))))
  (print-model stream model :|duim|)
  (format stream "%s%s (frame)
%s"
         $indentation section $double-indentation)
  (cond (name
    (format stream "frame.%s" name))
  (t
    (print-duim-make-code stream model :indentation $double-indentation)))
  (format stream ";
"))

(defmethod print-duim-make-code
    ((stream <stream>) (model <model-sheet>) &key (indentation $indentation)) (declare (dylan-results))
  (let ((name (model-name model))))
  (let ((info (model-class model))))
  (let ((children (model-children model))))
  (let ((arguments (as <deque> (model-arguments model)))))
  (format stream "make(<%s>" (info-name info))
  (unless (empty? children)
    (format stream ",
%s     children: vector(" indentation)
    (let ((indentation (concatenate indentation "                      "))))
    (loop for child in children ,
         separator = "" then format-to-string (",
%s" , indentation) do
      (let ((child-name (model-name child))))
      (format stream "%s" separator)
      (cond (child-name
        (format stream "frame.%s" child-name))
      (t
        (print-duim-make-code stream child :indentation indentation))))
    (format stream ")"))
  (loop while (not (empty? arguments)) do
    (let ((keyword (pop arguments))))
    (let ((value (pop arguments))))
    (format stream ",
%s     %s: %=" indentation keyword value))
  (format stream ")"))

(defmethod print-duim-make-code
    ((stream <stream>) (model <model-layout>) &key (indentation $indentation)) (declare (dylan-results))
  (let ((name (model-name model))))
  (let ((info (model-class model))))
  (let ((class (info-class info))))
  (dylan-select class
    <row-layout> , <column-layout> =>
      (let ((children (model-children model))))
      (format stream "%s ()
"
             (cond ((eq class <row-layout>) "horizontally") (t "vertically")))
      (unless (empty? children)
        (let ((indentation (concatenate indentation $indentation))))
        (loop for child in children do
          (let ((child-name (model-name child))))
          (format stream "%s" indentation)
          (cond (child-name
            (format stream "frame.%s" child-name))
          (t
            (print-duim-make-code stream child :indentation indentation)))
          (format stream ";
")))
      (format stream "%send" indentation)
    otherwise =>
      (next-method)))

(defmethod print-model
    ((stream <stream>) (model <model-sheet>) (code (eql :|duim|))) (declare (dylan-results))
  (let ((name (model-name model))))
  (let ((children (model-children model))))
  (loop for child in model . model-children do
    (print-model stream child code))
  (cond (name
    (format stream "%spane %s (frame)
%s"
           $indentation name $double-indentation)
    (print-duim-make-code stream model :indentation $double-indentation)
    (format stream ";
"))))

