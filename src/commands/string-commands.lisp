;;; Module:       commands-internals
;;; Synopsis:     Commands protocols and basic classes
;;; Author:       Scott McKay, Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ String-based commands

(defclass <string-command> (<command>) () (declare (dylan-modifiers open abstract)))

(defgeneric command-pattern-string
    ((command <string-command>)) (declare (dylan-modifiers open))) (=> pattern :: <string>)
(defgeneric command-argument-names
    ((command <string-command>)) (declare (dylan-modifiers open))) (=> argument-names :: <object-table>)
(defgeneric string-for-command
    ((command <string-command>)) (declare (dylan-modifiers open))) (=> string :: <string>)
(defgeneric string-for-argument
    (server (command <command>) (name <symbol>) value) (declare (dylan-modifiers open))) (=> string :: <string>)

(defclass <basic-string-command>
    (<basic-command> <string-command>) ((dylan-slot
  sealed constant slot command-pattern-string :: <string> ,
    :required-init-keyword :pattern-string)) (declare (dylan-modifiers open abstract primary)))


(define-macro string-command-definer
  (dylan-brace define ? modifiers:* string-command ? (class:name ? superclasses:*) ? slots:* end)
    => (dylan-brace define constant "$" ## ? class ## "-names" :: (equal <object-table> (make <table>))
	 define ? modifiers string-command-class ? (class ? superclasses)
	   sealed class slot command-argument-names :: (equal <object-table>
	     "$") ## ? class ## "-names"
	     :setter nil
	   ? slots
	  end
	 define string-command-slots ? class ? slots end))

(define-macro string-command-class-definer
  (dylan-brace define ? modifiers:* string-command-class ? (class:name ? superclasses:*) ? slots:* end)
    => (dylan-brace define ? modifiers class ? (class ? superclasses) ? slots end)
 :slots
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot:* ...) => (dylan-brace ? slot ...)
 :slot
  (dylan-brace ? modifiers:* named-argument ? arg-name:name is ? slot-name:name ? stuff:*)
    => (dylan-brace ? modifiers slot ? slot-name ? stuff)
  (dylan-brace ? other:*) => (dylan-brace ? other))

(define-macro string-command-slots-definer
  (dylan-brace define string-command-slots ? class:name end)
    => (dylan-brace)
  (dylan-brace define string-command-slots ? class:name
      ? modifiers:* named-argument ? arg-name:name is ? slot-name:name ? stuff:* ? more-slots:*
    end)
    => (dylan-brace "$" ## ? class ## (setf (aref "-names" ? :|arg-name|) ?) slot-name
         define string-command-slots ? class ? more-slots end)
  (dylan-brace define string-command-slots ? class:name
      ? other-slot:* ? more-slots:*
    end)
    => (dylan-brace define string-command-slots ? class ? more-slots end))


;/ Argument substitution

(defmethod string-for-command
    ((command <basic-string-command>)) (declare (dylan-results (string <string>)))
  (let ((server (command-server command))))
  (let ((pattern (command-pattern-string command))))
  (let ((length (size pattern))) (declare (dylan-type length <integer>)))
  (let ((result (make <stretchy-vector>))) (declare (dylan-type result <stretchy-object-vector>)))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (loop while (< i length) do
    (let ((char (aref pattern i))) (declare (dylan-type char <character>)))
    (dylan-case
      (and (and (equal char #\$) (< i (- length 2))) (equal (aref pattern (+ i 1)) #\()) =>
	(let ((open (+ i 1))))
	(let ((close (find-char pattern #\) :start open :end length))))
	(let ((name (and close (copy-sequence pattern :start (+ open 1) :end close)))))
	(let ((name (and name (as <symbol> name)))))
	(let ((getter (element (command-argument-names command) name :default nil))))
	(let ((object (and getter (getter command)))))
	(let ((string (string-for-argument server command name object))))
	(cond (getter
	  (loop for j :: <integer> from 0 below size (string) do
	    (add! result (aref string j)))
	  (setf i (+ close 1)))
	(t
	  (loop for j :: <integer> from i to (close | length - 1) do
	    (add! result (aref pattern j)))
	  (setf i (+ (or close (- length 1)) 1))))
      (and (and (equal char #\$) (< i (- length 2))) (equal (aref pattern (+ i 1)) #\$)) =>
	(add! result (aref pattern i))
	(setf i (+ i 2))
      otherwise =>
	(add! result (aref pattern i))
	(setf i (+ i 1))))
  (as <string> result))

; We get the server and the name into the action so that the value can be
; printed in special ways, e.g., some server might want booleans to be printed
; as "yes" and "no" for some arguments
(defmethod string-for-argument
    (server (command <command>) (name <symbol>) value)
 (declare (dylan-results (string <string>)))
  (object-to-string value))

(defmethod find-char
    ((string <string>) char &key :start (_start 0) :end (_end (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (block return
    (loop for index :: <integer> from _start below _end do
      (when (equal (aref string index) char)
	(return index)))))


;/ Value printing

(defgeneric object-to-string (object) (declare (dylan-modifiers open))) (=> string :: <string>)

; Default just uses 'format-to-string'
(defmethod object-to-string
    ((object <object>)) (declare (dylan-results (string <string>)))
  (format-to-string "%=" object))

(defmethod object-to-string
    ((string <string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <string>)))
  string)

(defmethod object-to-string
    ((char <character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <string>)))
  (make <string> :size 1 :fill char))

(defmethod object-to-string
    ((symbol <symbol>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <string>)))
  (as <string> symbol))

(defmethod object-to-string
    ((integer <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <string>)))
  (integer-to-string integer))

(defmethod object-to-string
    ((float <float>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <string>)))
  (float-to-string float))

(defmethod object-to-string
    ((sequence <sequence>)) (declare (dylan-results (string <string>)))
  (dylan-select size (sequence)
    0 => ""
    1 => (object-to-string (aref sequence 0))
    otherwise =>
      (reduce1 (lambda (s1 s2) (concatenate s1 ", " s2))
	      (map object-to-string sequence))))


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
