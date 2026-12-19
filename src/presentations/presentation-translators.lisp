;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation type translators macros

(export '(presentation-translator presentation-action drag-and-drop-translator
          command-translator make-presentation-translator make-presentation-action
          make-drag-and-drop-translator make-command-translator
          define-presentation-translator define-presentation-action
          define-drag-and-drop-translator define-command-translator
          presentation-translator-name presentation-translator-from
          presentation-translator-to presentation-translator-function
          presentation-translator-tester presentation-translator-tester-definitive
          presentation-translator-gesture presentation-translator-priority
          presentation-translator-documentation presentation-translator-kind
          invoke-presentation-translator apply-presentation-translator
          find-applicable-translators find-presentation-translators
          presentation-menu-entry presentation-menu-entry-translator
          presentation-menu-entry-label presentation-menu-entry-documentation
          presentation-menu-action call-presentation-menu presentation-menu-choice))

;; CL uses first-class constructors as well as global definer macros.
(defclass presentation-translator ()
  ((name :initarg :name :reader presentation-translator-name)
   (from :initarg :from :reader presentation-translator-from)
   (to :initarg :to :reader presentation-translator-to)
   (function :initarg :function :reader presentation-translator-function)
   (tester :initarg :tester :initform nil :reader presentation-translator-tester)
   (tester-definitive :initarg :tester-definitive :initform nil
                      :reader presentation-translator-tester-definitive)
   (gesture :initarg :gesture :initform :left :reader presentation-translator-gesture)
   (priority :initarg :priority :initform 0 :reader presentation-translator-priority)
   (documentation :initarg :documentation :initform nil
                  :reader presentation-translator-documentation)
   (kind :initarg :kind :initform :translator :reader presentation-translator-kind)
   ;; Old functional constructors receive only the object.  Definer macros set
   ;; this true so their bodies can use PRESENTATION, FRAME, SHEET, X, Y, EVENT.
   (context-arguments :initarg :context-arguments :initform nil
                      :reader translator-context-arguments-p)))

(defclass presentation-action (presentation-translator) ()
  (:default-initargs :to t :kind :action))
(defclass drag-and-drop-translator (presentation-translator) ()
  (:default-initargs :kind :drag-and-drop))
(defclass command-translator (presentation-translator) ()
  (:default-initargs :to 'command :kind :command))

(defmethod print-object ((translator presentation-translator) stream)
  (print-unreadable-object (translator stream :type t)
    (format stream "~S ~S -> ~S" (presentation-translator-name translator)
            (presentation-translator-from translator)
            (presentation-translator-to translator))))

(defun resolve-translator-command-table (table)
  (cond ((null table) nil)
        ((command-table-p table) table)
        ((symbolp table) (or (find-command-table table)
                             (error "No command table named ~S." table)))
        (t (error "Not a command table or command-table name: ~S." table))))

(defun install-presentation-translator (translator command-table errorp)
  (let ((table (resolve-translator-command-table command-table)))
    (when table (add-presentation-translator table translator :errorp errorp)))
  translator)

(defun translator-instance-options (options)
  (loop for (key value) on options by #'cddr
        unless (member key '(:command-table :errorp))
          append (list key value)))

(defun make-presentation-translator
    (from to function
     &key name tester tester-definitive (gesture :left) (priority 0) documentation
       command-table context-arguments (errorp nil))
  "Construct a translator, preserving (FROM TO FUNCTION &KEY TESTER).
FROM and TO are Lisp type specifiers. FUNCTION and TESTER receive the presented
object. :CONTEXT-ARGUMENTS T instead calls them with OBJECT followed by
:PRESENTATION, :CONTEXT-TYPE, :FRAME, :SHEET, :EVENT, :X and :Y as available.
A tester must not perform translation. Higher priorities are preferred; equal
priorities retain registration/caller order. :COMMAND-TABLE registers by :NAME."
  (install-presentation-translator
   (make-instance 'presentation-translator
                  :name (or name (gensym "PRESENTATION-TRANSLATOR-"))
                  :from from :to to :function function :tester tester
                  :tester-definitive tester-definitive :gesture gesture
                  :priority priority :documentation documentation
                  :context-arguments context-arguments)
   command-table errorp))

(defun make-presentation-action
    (from function &rest options &key name tester tester-definitive (gesture :left)
                                  (priority 0) documentation command-table
                                  context-arguments (errorp nil))
  (declare (ignore name tester tester-definitive gesture priority documentation
                   command-table context-arguments errorp))
  (install-presentation-translator
   (apply #'make-instance 'presentation-action :from from :function function
          :name (or (getf options :name) (gensym "PRESENTATION-ACTION-"))
          (translator-instance-options options))
   (getf options :command-table) (getf options :errorp)))

(defun make-drag-and-drop-translator
    (from to function &rest options &key name tester tester-definitive (gesture :left)
                                      (priority 0) documentation command-table
                                      context-arguments (errorp nil))
  (declare (ignore name tester tester-definitive gesture priority documentation
                   command-table context-arguments errorp))
  (install-presentation-translator
   (apply #'make-instance 'drag-and-drop-translator :from from :to to :function function
          :name (or (getf options :name) (gensym "DRAG-AND-DROP-TRANSLATOR-"))
          (translator-instance-options options))
   (getf options :command-table) (getf options :errorp)))

(defun make-command-translator
    (from function &rest options &key name tester tester-definitive (gesture :left)
                                  (priority 0) documentation command-table
                                  context-arguments (errorp nil))
  "FUNCTION builds, but does not execute, a command for the selected object.
The returned oid may be a command object, function, command class/name, or a
list whose first element is a command class/name and whose tail contains initargs."
  (declare (ignore name tester tester-definitive gesture priority documentation
                   command-table context-arguments errorp))
  (install-presentation-translator
   (apply #'make-instance 'command-translator :from from :function function
          :name (or (getf options :name) (gensym "COMMAND-TRANSLATOR-"))
          (translator-instance-options options))
   (getf options :command-table) (getf options :errorp)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun translator-definition-options (options)
    (loop for (key value) on options by #'cddr
          unless (member key '(:command-table :errorp))
            append (list key value))))

(defmacro define-presentation-translator (name (from to &rest options) arglist &body body)
  "Define and optionally register a named translator.
\(NAME (FROM TO :COMMAND-TABLE table :TESTER function :GESTURE gesture
       :PRIORITY priority :TESTER-DEFINITIVE boolean :DOCUMENTATION string)
      (OBJECT &KEY PRESENTATION CONTEXT-TYPE FRAME SHEET EVENT X Y) ...)."
  `(defparameter ,name
     (make-presentation-translator
      ',from ',to (lambda ,arglist ,@body) :name ',name :context-arguments t
      ,@(translator-definition-options options)
      :command-table ,(getf options :command-table) :errorp ,(getf options :errorp))))

(defmacro define-presentation-action (name (from &rest options) arglist &body body)
  `(defparameter ,name
     (make-presentation-action
      ',from (lambda ,arglist ,@body) :name ',name :context-arguments t
      ,@(translator-definition-options options)
      :command-table ,(getf options :command-table) :errorp ,(getf options :errorp))))

(defmacro define-drag-and-drop-translator (name (from to &rest options) arglist &body body)
  `(defparameter ,name
     (make-drag-and-drop-translator
      ',from ',to (lambda ,arglist ,@body) :name ',name :context-arguments t
      ,@(translator-definition-options options)
      :command-table ,(getf options :command-table) :errorp ,(getf options :errorp))))

(defmacro define-command-translator (name (from &rest options) arglist &body body)
  `(defparameter ,name
     (make-command-translator
      ',from (lambda ,arglist ,@body) :name ',name :context-arguments t
      ,@(translator-definition-options options)
      :command-table ,(getf options :command-table) :errorp ,(getf options :errorp))))


;/ Basic global presentation translators

(defun identity-translator (presentation)
  (values (presentation-object presentation) (presentation-type presentation)))

(defun identity-translator-applicable-p (presentation context-type)
  (presentation-subtype-p (presentation-type presentation) context-type))

(defun translator-event-matches-p (translator event)
  (or (null event)
      (let ((gesture (presentation-translator-gesture translator)))
        (or (null gesture)
            (let ((gesture (if (typep gesture 'gesture)
                               gesture
                               (make-gesture
                                :button (case gesture
                                          (:left 1) (:middle 2) (:right 3)
                                          (:drag 1) (otherwise gesture))))))
              (event-matches-gesture-p event gesture))))))

(defgeneric invoke-presentation-translator
    (translator presentation context-type &rest options
     &key frame sheet event x y &allow-other-keys))
(defmethod invoke-presentation-translator
    ((translator presentation-translator) presentation context-type &rest options
     &key frame sheet event x y &allow-other-keys)
  (declare (ignore frame sheet event x y))
  (let ((function (presentation-translator-function translator)))
    (if (translator-context-arguments-p translator)
        (apply function (presentation-object presentation)
               :presentation presentation :context-type context-type options)
        (funcall function (presentation-object presentation)))))

(defun call-presentation-tester (translator presentation context-type options)
  (let ((tester (presentation-translator-tester translator)))
    (or (null tester)
        (if (translator-context-arguments-p translator)
            (apply tester (presentation-object presentation)
                   :presentation presentation :context-type context-type options)
            (funcall tester (presentation-object presentation))))))

(defun collect-registered-translators (translators frame command-table)
  (let ((explicit (cond ((null translators) nil)
                        ((listp translators) (copy-list translators))
                        (t (list translators))))
        (registered nil)
        (table (resolve-translator-command-table
                (or command-table (and frame (frame-command-table frame))))))
    (when table
      (do-presentation-translators
       (lambda (translator owner)
         (declare (ignore owner))
         (pushnew translator registered :test #'eq))
       table :do-inherited t))
    (append explicit
            (remove-if (lambda (translator) (member translator explicit :test #'eq))
                       (nreverse registered)))))

(defun find-applicable-translators
    (presentation type translators
     &key frame sheet event command-table (include-menu-action t))
  "Return applicable explicit translators without executing any translation.
Candidates are sorted stably by decreasing priority before testers run, making
both tester side effects and results deterministic. Tester errors propagate."
  (let* ((candidates
           (remove-if-not
            (lambda (translator)
              (and (presentation-subtype-p (presentation-type presentation)
                                           (presentation-translator-from translator))
                   (presentation-subtype-p (presentation-translator-to translator) type)
                   (or include-menu-action
                       (not (eq (presentation-translator-name translator)
                                'presentation-menu-action)))
                   (translator-event-matches-p translator event)))
            (collect-registered-translators translators frame command-table)))
         (ordered (stable-sort candidates #'> :key #'presentation-translator-priority)))
    (remove-if-not
     (lambda (translator)
       (call-presentation-tester translator presentation type
                                 (list :frame frame :sheet sheet :event event)))
     ordered)))

(defun find-presentation-translators (presentation type &rest options)
  (apply #'find-applicable-translators presentation type nil options))

(defgeneric apply-presentation-translator
    (translator presentation context-type &rest options
     &key frame sheet event x y &allow-other-keys)
  (:documentation "Translate once, returning VALUE and its actual TYPE."))
(defmethod apply-presentation-translator
    ((translator presentation-translator) presentation context-type &rest options
     &key frame sheet event x y &allow-other-keys)
  (declare (ignore frame sheet event x y))
  (multiple-value-bind (value actual-type)
      (apply #'invoke-presentation-translator translator presentation context-type options)
    (let ((actual-type (or actual-type (presentation-translator-to translator))))
      (unless (presentation-typep value actual-type)
        (error 'type-error :datum value :expected-type actual-type))
      (values value actual-type))))


;;; A menu entry with translator NIL denotes identity selection.
;; PRESENTATION-MENU-ENTRY is defined with the sheet protocol in descriptor order.

(defun applicable-menu-entries
    (presentation context-type &rest options &key translators &allow-other-keys)
  (let* ((options (loop for (key value) on options by #'cddr
                        unless (eq key :translators) append (list key value)))
         (translators (apply #'find-applicable-translators
                             presentation context-type translators
                             :include-menu-action nil options))
         (entries
           (loop for translator in translators collect
                 (make-presentation-menu-entry
                  translator presentation context-type
                  (or (presentation-translator-documentation translator)
                      (string-capitalize (presentation-translator-name translator)))
                  (presentation-translator-documentation translator)))))
    (when (identity-translator-applicable-p presentation context-type)
      (setf entries
            (append entries
                    (list (make-presentation-menu-entry
                           nil presentation context-type
                           (format nil "Select ~A" (presentation-type presentation))
                           "Use the presentation without translation.")))))
    entries))

(defmethod presentation-menu-choice (sheet entries &key presentation frame x y label)
  (declare (ignore presentation frame x y label))
  (let ((chooser (and (typep sheet 'presentation-sheet)
                      (presentation-menu-choice-function sheet))))
    (when chooser (funcall chooser entries))))

(defun chosen-menu-entry (choice entries)
  (cond ((null choice) nil)
        ((and (integerp choice) (<= 0 choice) (< choice (length entries)))
         (nth choice entries))
        ((typep choice 'presentation-menu-entry) choice)
        (t (find choice entries :key #'presentation-menu-entry-translator :test #'eq))))

(defgeneric call-presentation-menu
    (presentation input-context frame
     &key sheet x y for-menu-p label event translators command-table))
(defmethod call-presentation-menu
    (presentation input-context frame
     &key sheet x y for-menu-p label event translators command-table)
  (declare (ignore for-menu-p))
  (let* ((context-type (if (consp input-context)
                           (input-context-type (first input-context))
                           (or input-context t)))
         (entries (applicable-menu-entries
                   presentation context-type :frame frame :sheet sheet :event nil
                   :translators translators :command-table command-table))
         (choice (presentation-menu-choice sheet entries :presentation presentation
                                           :frame frame :x x :y y :label label))
         (entry (chosen-menu-entry choice entries)))
    (cond ((eq choice :pending) (values nil nil nil nil))
          ((null entry) (values nil nil nil nil))
          ((presentation-menu-entry-translator entry)
           (multiple-value-bind (value type)
               (apply-presentation-translator
                (presentation-menu-entry-translator entry) presentation context-type
                :frame frame :sheet sheet :event event :x x :y y)
             (values value type presentation (presentation-menu-entry-translator entry))))
          (t (multiple-value-bind (value type) (identity-translator presentation)
               (values value type presentation nil))))))

(define-presentation-action presentation-menu-action
    (t :command-table *global-command-table* :documentation "Menu" :gesture :right)
    (object &key presentation frame sheet x y event &allow-other-keys)
  (declare (ignore object))
  (call-presentation-menu presentation *input-context* frame
                          :sheet sheet :x x :y y :event event
                          :for-menu-p t))
