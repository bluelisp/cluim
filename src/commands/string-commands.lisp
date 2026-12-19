;;; Module:       commands-internals
;;; Synopsis:     Commands protocols and basic classes
;;; Author:       Scott McKay, Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(string-command basic-string-command command-pattern-string command-argument-names
          string-for-command string-for-argument object-to-string define-string-command
          define-string-command-class define-string-command-slots))

;/ String-based commands

(defclass string-command (command) ())

(defgeneric command-pattern-string
    (command))
(defgeneric command-argument-names
    (command))
(defgeneric string-for-command
    (command))
(defgeneric string-for-argument
    (server command name value))

(defclass basic-string-command
    (basic-command string-command)
  ((command-pattern-string :reader command-pattern-string :type string
                           :initarg :pattern-string :initform (error "Missing :PATTERN-STRING."))
   ;; CL uses an alist of (name . getter) pairs, also usable without a class macro.
   (command-argument-names :reader command-argument-names
                           :initarg :argument-names :initform nil)))


;; Use DEFCLASS syntax with :ARGUMENT name on each named slot. For example,
;; (define-string-command editor-command (basic-string-command)
;;   ((path :argument :pathname :initarg :pathname)))
(defmacro define-string-command (class superclasses slots &rest options)
  `(progn
     (define-string-command-class ,class ,superclasses ,slots ,@options)
     (define-string-command-slots ,class ,slots)))

(defmacro define-string-command-class (class superclasses slots &rest options)
  `(defclass ,class ,superclasses
     ,(loop for slot in slots
            collect (if (consp slot)
                        (cons (car slot)
                              (loop for (key value) on (cdr slot) by #'cddr
                                    unless (eq key :argument) append (list key value)))
                        slot))
     ,@options))

(defmacro define-string-command-slots (class slots)
  ;; Generate getters in the client package without interning pattern text.
  `(defmethod command-argument-names ((command ,class))
     (append (list ,@(loop for slot in slots
                           for name = (and (consp slot) (getf (cdr slot) :argument))
                           when name collect
                             `(cons ',name (lambda (object) (slot-value object ',(car slot))))))
             (when (next-method-p) (call-next-method)))))


;/ Argument substitution

(defgeneric find-char (string char &key start end))
(defgeneric object-to-string (object))

(defmethod string-for-command
    ((command basic-string-command))
  (let* ((server (command-server command))
         (pattern (command-pattern-string command))
         (length (length pattern))
         (names (command-argument-names command))
         (i 0))
    (with-output-to-string (result)
      (loop while (< i length) do
        (let ((char (aref pattern i)))
          (cond
            ((and (char= char #\$) (< i (- length 2)) (char= (aref pattern (+ i 1)) #\())
             (let* ((open (+ i 1))
                    (close (find-char pattern #\) :start open :end length))
                    (name (and close (subseq pattern (+ open 1) close)))
                    (entry (and name (assoc name names :test #'string-equal)))
                    (getter (cdr entry))
                    (object (and getter (funcall getter command))))
               (cond (getter
                      (write-string (string-for-argument server command (car entry) object) result)
                      (setf i (+ close 1)))
                     (t
                      (write-string pattern result :start i :end (if close (1+ close) length))
                      (setf i (+ (or close (- length 1)) 1))))))
            ((and (char= char #\$) (< i (- length 2)) (char= (aref pattern (+ i 1)) #\$))
             (write-char (aref pattern i) result)
             (setf i (+ i 2)))
            (t
             (write-char (aref pattern i) result)
             (setf i (+ i 1)))))))))

; We get the server and the name into the action so that the value can be
; printed in special ways, e.g., some server might want booleans to be printed
; as "yes" and "no" for some arguments
(defmethod string-for-argument
    (server (command command) (name symbol) value)
  (declare (ignore server))
  (object-to-string value))

(defmethod find-char
    ((string string) char &key (start 0) (end (length string)))
  (position char string :start start :end end))


;/ Value printing

;; OBJECT-TO-STRING is declared above its first call.

; Default just uses 'format-to-string'
(defmethod object-to-string
    (object)
  (format nil "~S" object))

(defmethod object-to-string
    ((string string))
  string)

(defmethod object-to-string
    ((char character))
  (string char))

(defmethod object-to-string
    ((symbol symbol))
  (symbol-name symbol))

(defmethod object-to-string
    ((integer integer))
  (write-to-string integer :base 10 :radix nil))

(defmethod object-to-string
    ((float float))
  (princ-to-string float))

(defmethod object-to-string
    ((sequence sequence))
  (case (length sequence)
    (0 "")
    (1 (object-to-string (elt sequence 0)))
    (otherwise
      (format nil "~{~A~^, ~}" (map 'list #'object-to-string sequence)))))


;/ Sample usage

#|
define open abstract primary string-command <editor-command> (<basic-string-command>)
  named-argument pathname is %pathname     :: <string>,
    required-init-keyword: pathname:;
  named-argument start-line is %start-line :: <integer> = 0,
    init-keyword: start-line:;
  named-argument start-col  is %start-col  :: <integer> = 0,
    init-keyword: start-col:;
  named-argument end-line   is %end-line   :: <integer> = 0,
    init-keyword: end-line:;
  named-argument end-col    is %end-col    :: <integer> = 0,
    init-keyword: end-col:;
end string-command <editor-command>;


define sealed class <lisp-new-file-command> (<editor-command>)
  keyword pattern-string: = "(new-file \"$(pathname)\");";
end class <lisp-new-file-command>;

define sealed class <lisp-open-file-command> (<editor-command>)
  keyword pattern-string: = "(open-file \"$(pathname)\")"
			    "(go-to \"$(pathname)\" $(start-line) $(start-col))"
end class <lisp-open-file-command>;

define sealed class <lisp-close-file-command> (<editor-command>)
  keyword pattern-string: = "(close-file \"$(pathname)\");";
end class <lisp-close-file-command>;


define sealed class <dde-new-file-command> (<editor-command>)
  keyword pattern-string: = "FileNew($(pathname));";
end class <dde-new-file-command>;

define sealed class <dde-open-file-command> (<editor-command>)
  keyword pattern-string: = "FileOpen($(pathname));"
			    "GoTo($(pathname), $(start-line), $(start-col));"
end class <dde-open-file-command>;

define sealed class <dde-close-file-command> (<editor-command>)
  keyword pattern-string: = "FileClose($(pathname));";
end class <dde-close-file-command>;
|#
