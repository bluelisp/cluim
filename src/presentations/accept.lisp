;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ 'accept' and friends

(export '(*input-context* input-context-type input-context-tag do-with-input-context
          find-applicable-presentation select-presentation sheet-accept accept
          highlight-applicable-presentation dispatch-presentation-command
          execute-presentation-command display-accept-prompt))

;;; Dynamic contexts, innermost first. An optional tag function consumes the
;;; selected object and its actual type, e.g. to exit an enclosing input loop.
; A list of conses
;; The special variable is declared in presentation-defs for earlier callers.

(defun input-context-type
    (context-entry)
  (car context-entry))

(defun input-context-tag
    (context-entry)
  (cdr context-entry))


;; CL point input uses the recording medium and explicit device coordinates.
;; The compatible protocol also accepts the original interactive view/default
;; options.  The fully compatible call shapes are:
;;   (ACCEPT type sheet x y &key default translators transform clip ...)
;;   (ACCEPT type sheet &key view default default-type provide-default
;;                         prompt prompt-mode translators ...)
;; SHEET-ACCEPT has the corresponding sheet-first argument order.  Its &REST
;; boundary is intentional: older positional coordinates must reach the method
;; without being mistaken for keywords by a generic-function lambda list.
(defgeneric sheet-accept (sheet type &rest options))

(defun accept (type sheet &rest options)
  "Select an object and return exactly two values: OBJECT and actual TYPE.
A miss returns NIL NIL.  A supplied, provided default returns DEFAULT and
DEFAULT-TYPE (or the requested TYPE).  A selected NIL is distinguished by its
actual type, for example NULL."
  (apply ;---*** Massage arguments...
   #'sheet-accept sheet type options))

(defun canonical-accept-options (options)
  "Normalize old positional point input and original positional VIEW."
  (cond ((and (rest options)
              (not (keywordp (first options)))
              (not (keywordp (second options))))
         (list* :x (first options) :y (second options) :point-p t (cddr options)))
        ((and options (not (keywordp (first options))))
         (list* :view (first options) (rest options)))
        (t options)))

(defmethod sheet-accept ((medium recording-medium) type &rest options)
  (apply #'do-accept type medium (canonical-accept-options options)))
(defmethod sheet-accept ((sheet presentation-sheet) type &rest options)
  (apply #'do-accept type sheet (canonical-accept-options options)))

(defgeneric select-presentation
    (medium x y &key translators transform clip frame sheet event command-table)
  (:documentation "Return the translated object, its type and the selected record,
or three NILs. A matching context tag receives the object and type before return."))

(defun do-with-input-context
    (type override body-function context-function)
  (let ((*input-context* (cons (cons type context-function) (unless override *input-context*))))
    (funcall body-function)))

(defgeneric presentation-history (source))
(defmethod presentation-history ((medium recording-medium))
  (medium-output-history medium))
(defmethod presentation-history ((sheet presentation-sheet))
  (sheet-output-history sheet))
;; Independent media implement MEDIUM-OUTPUT-HISTORY; no concrete sequence
;; history or RECORD-VECTOR operation is required by the selection algorithm.
(defmethod presentation-history ((medium medium))
  (medium-output-history medium))

(defun presentation-selection-medium (source sheet)
  (cond (sheet (or (sheet-medium sheet) source))
        ((typep source 'presentation-sheet) (or (sheet-medium source) source))
        (t source)))

(defun applicable-presentation-candidates
    (source x y &key translators (transform +identity-transform+) clip
                  frame sheet event command-table)
  "Collect candidates without invoking translator functions.
Contexts are innermost first. Within a context, children precede their enclosing
presentation and siblings are visited frontmost first. Explicit translators are
preferred over identity on each record; priority ordering is stable."
  (let ((history (presentation-history source))
        (hit-medium (presentation-selection-medium source sheet)))
    (labels ((visit (record context transform)
               (let ((candidates
                       (when (typep record 'composite-output-record)
                         (let ((child-transform
                                 (compose-transforms transform (sheet-transform record))))
                           (loop for child in (reverse (coerce (output-record-children record) 'list))
                                 append (visit child context child-transform))))))
                 (when (and (typep record 'abstract-presentation-record)
                            (presentation-position-test record x y :medium hit-medium
                                                        :transform transform :clip clip))
                   (let* ((type (input-context-type context))
                          (found (find-applicable-translators
                                  record type translators
                                  :frame frame :sheet sheet :event event
                                  :command-table command-table)))
                     (setf candidates
                           (append
                            candidates
                            (loop for translator in found
                                  collect (make-presentation-candidate record translator context))
                            (when (and (identity-translator-applicable-p record type)
                                       (or (null event)
                                           (event-matches-gesture-p
                                            event (make-gesture :button 1 :modifier-state
                                                                (event-modifier-state event)))))
                              (list (make-presentation-candidate record nil context)))))))
                 candidates)))
      (dolist (context *input-context* nil)
        (let ((candidates (visit history context transform)))
          (when candidates (return candidates)))))))

(defun find-applicable-presentation
    (medium x y &key translators (transform +identity-transform+) clip
                  frame sheet event command-table)
  "Search without executing any translator. Return record, translator and context."
  (let ((candidate (first (applicable-presentation-candidates
                           medium x y :translators translators :transform transform
                           :clip clip :frame frame :sheet sheet :event event
                           :command-table command-table))))
    (if candidate
        (values (presentation-candidate-record candidate)
                (presentation-candidate-translator candidate)
                (presentation-candidate-context candidate))
        (values nil nil nil))))

(defgeneric highlight-applicable-presentation
    (medium x y &key translators transform clip frame sheet event command-table)
  (:documentation "Highlight the selected presentation without translating it."))
(defmethod highlight-applicable-presentation
    (medium x y &key translators (transform +identity-transform+) clip
                  frame sheet event command-table)
  (multiple-value-bind (record translator context)
      (find-applicable-presentation medium x y :translators translators
                                    :transform transform :clip clip :frame frame
                                    :sheet sheet :event event :command-table command-table)
    (declare (ignore translator context))
    (when record (highlight-presentation record (or sheet medium) :highlight))
    record))

(defmethod select-presentation
    (source x y &key translators (transform +identity-transform+) clip
                  frame sheet event command-table)
  (let ((frame (or frame (and (typep source 'presentation-sheet) (sheet-frame source))))
        (sheet (or sheet (and (typep source 'presentation-sheet) source))))
    (multiple-value-bind (record translator context)
        (find-applicable-presentation source x y :translators translators
                                      :transform transform :clip clip :frame frame
                                      :sheet sheet :event event :command-table command-table)
      (unless record (return-from select-presentation (values nil nil nil)))
      (multiple-value-bind (value type)
          (if translator
              (apply-presentation-translator translator record (input-context-type context)
                                             :frame frame :sheet sheet :event event :x x :y y)
              (identity-translator record))
        (when (and translator
                   (not (presentation-subtype-p type (presentation-translator-to translator))))
          (error 'type-error :datum value :expected-type (presentation-translator-to translator)))
        (unless (presentation-typep value type)
          (error 'type-error :datum value :expected-type type))
        (when (input-context-tag context) (funcall (input-context-tag context) value type))
        (values value type record)))))

(defun accept-default (type options)
  (let ((default-p (loop for tail on options by #'cddr
                         thereis (eq (car tail) :default))))
    (if (and default-p (getf options :provide-default t))
        (let* ((default (getf options :default))
               (default-type (or (getf options :default-type) type)))
          (unless (presentation-typep default type)
            (error 'type-error :datum default :expected-type type))
          (unless (presentation-typep default default-type)
            (error 'type-error :datum default :expected-type default-type))
          (values default default-type))
        (values nil nil))))

(defun accept-point (type sheet options)
  (let ((x (getf options :x))
        (y (getf options :y)))
    (unless (and (realp x) (realp y))
      (error "Point acceptance requires real :X and :Y coordinates."))
    (with-input-context (type :override t)
      (multiple-value-bind (value actual-type record)
          (select-presentation sheet x y
                               :translators (getf options :translators)
                               :transform (getf options :transform +identity-transform+)
                               :clip (getf options :clip)
                               :frame (getf options :frame)
                               :sheet (getf options :sheet)
                               :event (getf options :event)
                               :command-table (getf options :command-table))
        (if record (values value actual-type) (accept-default type options))))))

(defgeneric display-accept-prompt (sheet type prompt prompt-mode &key default view))
(defmethod display-accept-prompt ((sheet presentation-sheet) type prompt prompt-mode
                                  &key default view)
  (declare (ignore prompt-mode view))
  (let ((text (cond ((functionp prompt) (funcall prompt sheet type default))
                    ((stringp prompt) prompt)
                    (prompt (format nil "Select ~A" (describe-presentation-type type sheet))))))
    (when text (presentation-pointer-documentation sheet text))))

(defun presentation-accept-ready-p (sheet)
  (let ((state (presentation-interaction-state sheet)))
    (or (getf state :cancelled)
        (getf state :use-default)
        (plusp (getf state :generation 0)))))

(defgeneric await-presentation-accept (port sheet))
(defmethod await-presentation-accept (port (sheet presentation-sheet))
  (declare (ignore port))
  (loop until (presentation-accept-ready-p sheet) do
    (handle-event (event-handler sheet) (read-event sheet))))

(defun accept-interactive (type sheet options)
  (unless (typep sheet 'presentation-sheet)
    ;; Headless media retain the useful nonblocking default behavior.
    (return-from accept-interactive (accept-default type options)))
  (let ((old-state (presentation-interaction-state sheet))
        (old-documentation (presentation-documentation sheet)))
    (unwind-protect
         (with-input-context (type :override t)
           (display-accept-prompt sheet type (getf options :prompt t)
                                  (getf options :prompt-mode :normal)
                                  :default (getf options :default) :view (getf options :view))
           (setf (presentation-interaction-state sheet)
                 (list :accepting t :generation 0
                       :translators (getf options :translators (presentation-sheet-translators sheet))
                       :transform (getf options :transform (presentation-selection-transform sheet))
                       :clip (getf options :clip (presentation-selection-clip sheet))
                       :allow-default (and (getf options :provide-default t)
                                           (loop for tail on options by #'cddr
                                                 thereis (eq (car tail) :default)))))
           (let ((frame (sheet-frame sheet)))
             (await-presentation-accept (or (port sheet) (and frame (frame-port frame))) sheet))
           (let ((state (presentation-interaction-state sheet)))
             (cond ((getf state :cancelled) (values nil nil))
                   ((getf state :use-default) (accept-default type options))
                   (t (values (getf state :value) (getf state :type))))))
      (when (presentation-interaction-state sheet)
        (cancel-presentation-menu sheet)
        (presentation-pointer-documentation sheet old-documentation)
        (setf (presentation-interaction-state sheet) old-state)))))

(defmethod do-accept (type sheet &rest options)
  (if (getf options :point-p)
      (accept-point type sheet options)
      (accept-interactive type sheet options)))

;; Named standard types have independent extension points even though their
;; point-acceptance behavior is shared. Limited integers/floats and compound
;; MEMBER/ENUMERATION/SUBSET specifiers use the default method.
(macrolet ((standard-acceptors (&rest types)
             `(progn
                ,@(loop for type in types collect
                        `(defmethod do-accept ((type (eql ',type)) sheet &rest options)
                           (declare (ignore sheet options))
                           (call-next-method))))))
  (standard-acceptors real integer float string keyword boolean sequence))


;/ Command presentation dispatch

(defun presentation-command-enabled-p (command frame command-table)
  (or (null frame)
      (not (fboundp 'command-enabled-p))
      (and (funcall (symbol-function 'command-enabled-p) command frame
                    :command-table (or command-table (frame-command-table frame)))
           ;; Disabling a command class also disables an initarg list headed by
           ;; that class; a particular list can independently be disabled too.
           (or (not (consp command))
               (funcall (symbol-function 'command-enabled-p) (car command) frame
                        :command-table (or command-table (frame-command-table frame)))))))

(defun execute-presentation-command
    (command &key frame sheet event record client server invoker command-table
               (context-p (or frame sheet event record client server invoker)))
  "Execute COMMAND at most once and preserve every value returned by the command.
When context exists, SERVER defaults to FRAME, CLIENT to SHEET or FRAME, and
INVOKER to the selected RECORD, SHEET or FRAME. With no context the historical
zero-initarg EXECUTE-COMMAND-TYPE dispatch is retained."
  (when (presentation-command-enabled-p command frame command-table)
    (if context-p
        (execute-command-type command
                              :server (or server frame)
                              :client (or client sheet frame)
                              :invoker (or invoker record sheet frame))
        (execute-command-type command))))

(defun dispatch-presentation-command
    (medium x y translators &key (transform +identity-transform+) clip
                            frame sheet event command-table)
  "Execute only the selected enabled command, preserving its multiple values."
  (let ((frame (or frame (and sheet (sheet-frame sheet)))))
    (with-input-context ('command :override t)
      (multiple-value-bind (command type record)
          (select-presentation medium x y :translators translators :transform transform
                               :clip clip :frame frame :sheet sheet :event event
                               :command-table command-table)
        (declare (ignore type))
        (when command
          (execute-presentation-command command :frame frame :sheet sheet :event event
                                        :record record :command-table command-table))))))
