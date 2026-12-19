;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command tables

(in-package #:cluim)

(export '(command-table command-table-p make-command-table find-command-table
          remove-command-table *global-command-table* *user-command-table*
          command-table-name command-table-inherit-from command-table-commands
          command-table-menu command-table-accelerators do-command-table-inheritance
          add-command remove-command command-present-p command-accessible-p
          do-command-table-commands find-command find-command-by-accelerator
          do-command-table-accelerators execute-accelerator
          command-decorator decorator-object decorator-type decorator-label
          decorator-accelerator decorator-mnemonic add-command-table-menu-item
          remove-command-table-menu-item do-command-table-menu-items
          do-command-table-menu-commands command-table-resource-id
          decorator-documentation decorator-image decorator-options decorator-resource-id
          define-command-table define-command-table-variable define-command-table-menu
          standard-command-table command-table-translators %translators-cache
          add-command-line-name remove-command-line-name do-command-line-names
          command-line-name-for-command command-table-completion-alist
          presentation-translator-name add-presentation-translator
          remove-presentation-translator do-presentation-translators
          remove-presentation-translator-entirely clear-presentation-translator-caches
          make-command-menu-bar make-menus-from-command-table
          make-menu-from-command-table-menu make-command-tool-bar
          do-frame-commands do-command-menu-gadgets normalize-command-gesture))

; Command table registry, maps command table names to command tables
(defvar *command-tables* (make-hash-table :test 'equal))
(defvar *completion-cache-tick* 0)
(defvar *translators-cache-tick* 0)
(defun find-command-table (name) (gethash name *command-tables*))

;;; COMMAND-DECORATOR is defined in its original decorators.lisp file.
;;; Direct membership and menu entries are distinct: a command need not have
;;; a menu item, and removing one menu item need not uninstall its command.

; Command tables are a way of grouping a set of related command objects
; or "command functions" and providing user interfaces to the commands.
; Interaction styles include via pull-down menus, keystroke accelerators,
; direct manipulations (such as presentation translations and drag&drop),
; and command lines.
(defclass command-table ()
  (; A symbol that names the command table
   (name :initarg :name :initform (error "Command table requires :NAME.")
         :reader command-table-name)
   ; A sequence of command tables from which this one inherits
   (parents :initform nil :reader command-table-inherit-from)
   ; A table of all the commands in this command table; the key is a
   ; <command-oid> object, the value is the command line name string
   ; or a boolean
   (commands :initform (make-hash-table :test 'eq) :reader command-table-commands)
   ; This is a sequence of decorators used to build menu and tool bars, etc.
   (menu :initform nil :accessor command-table-menu)
  ; A cache of all the keystroke accelerators for this command table
   (accelerators :initform nil :accessor %accelerators)
  #|
  //--- This belongs in a command-line layer
  // A sorted sequence that maps from command-line names to <command-oid>
  // objects for this command table; entries are a pair consisting of the
  // command line name string and the <command-oid>
  sealed slot %command-line-names :: false-or(<stretchy-object-vector>) = #f;
  // A completion alist of command line names for this command table and
  // all the command tables it inherits from
  sealed slot %completion-alist = #f;
  sealed slot %completion-alist-tick = 0;
  |#
  #|
  //--- This belongs in a presentation layer
  // The set of presentation translators for this command table
  sealed slot command-table-translators :: false-or(<stretchy-object-vector>) = #f;
  sealed slot %translators-cache :: false-or(<object-table>) = #f;
  |#
  ; // A resource id for creating menus from this command table
   (resource-id :initarg :resource-id :initform nil :reader command-table-resource-id)))

;;; The concrete command table adds the command-line and presentation caches
;;; described by the original class. The protocol class remains directly
;;; instantiable for compatibility with existing CL callers.
(defclass standard-command-table (command-table)
  ((command-line-names :initform nil :accessor %command-line-names)
   (completion-alist :initform nil :accessor %completion-alist)
   (completion-alist-tick :initform -1 :accessor %completion-alist-tick)
   (translators :initform nil :accessor command-table-translators)
   (translators-cache :initform (make-hash-table :test #'eq)
                      :reader %translators-cache)))

(defclass concrete-command-table (standard-command-table) ())

(defun command-table-p (object) (typep object 'command-table))

(defun frame-command-bars-depend-on-p (root table)
  (let ((visited (make-hash-table :test #'eq)))
    (labels ((visit (current)
               (when (and current (not (gethash current visited)))
                 (setf (gethash current visited) t)
                 (or (eq current table)
                     (some #'visit (command-table-inherit-from current))
                     (some (lambda (item)
                             (let ((object (decorator-object item)))
                               (and (command-table-p object) (visit object))))
                           (command-table-menu current))))))
      (visit root))))

(defun notify-frame-command-bar-changes (table)
  (dolist (frame *frames-with-command-bars*)
    (when (frame-command-bars-depend-on-p (frame-command-table frame) table)
      (note-command-table-changed (frame-manager frame) frame))))

(defmethod (setf command-table-menu) :after (menu (table command-table))
  (declare (ignore menu))
  (setf (%accelerators table) nil)
  (notify-frame-command-bar-changes table))

(defgeneric (setf command-table-inherit-from) (parents table))
(defmethod (setf command-table-inherit-from) (parents (table command-table))
  (unless (eq parents (command-table-inherit-from table))
    (unless (every #'command-table-p parents) (error "Invalid command parents: ~S" parents))
    (setf (slot-value table 'parents) (map 'list #'identity parents))
    (incf *completion-cache-tick*)
    (incf *translators-cache-tick*)
    (when (typep table 'standard-command-table)
      (setf (%completion-alist table) nil)
      (clrhash (%translators-cache table)))
    #| command-table.%completion-alist := #f; |#
    #| when (command-table.%translators-cache)
         remove-all-keys!(command-table.%translators-cache)
       end |#
    (notify-frame-command-bar-changes table))
  parents)


;/ Making command tables

; define command-table *compiler* (*file*, *edit*)
;   command-table {a command table decorator}
;   menu      {a menu decorator}
;   command   {a command or function decorator}
;   menu-item "Compile" [of <command>] = compile-file
;   menu-item "Load"    [of <command>] = make(<command, function: load-file);
;   menu-item "Help"    [of <command>] = <help-command>;
;   menu-item "About"   [of <command>] = (<help-command>, about?: #t);
; end
(defmacro define-command-table (name parents &body items)
  "Declare a named table. Items include (:menu-item label command &rest keys),
(:separator [label]), (:include table [label]), (:inherit-menu mode) and (:resource-id id)."
  `(progn
     (define-command-table-variable ,name ,parents ,@items)
     (define-command-table-menu ,name ,@items)
     ,name))

(defmacro define-command-table-variable (name parents &body items)
  `(defparameter ,name
     (make-command-table :name ',name :inherit-from (list ,@parents)
                         ,@(loop for item in items
                                 when (member (first item) '(:inherit-menu :resource-id))
                                   append item))))

#|
//--- Used to be this...
define macro command-table-variable-definer
  { define command-table-variable ?:name (?supers:*) ?options:* end }
    => { define variable ?name :: <standard-command-table>
           = make(<command-table>,
                  name: ?#"name",
                  inherit-from: vector(?supers), ?options) }
 supers:
  { } => { }
  { ?super:*, ... } => { ?super, ... }
 options:
  { } => { }
  { ?option:*; ... } => { ?option, ... }
 option:
  { inherit-menu ?:expression } => { inherit-menu: ?expression }
  { resource-id  ?:expression } => { resource-id:  ?expression }
  { command-table ?:expression } => { }
  { command   ?:expression } => { }
  { menu      ?:expression } => { }
  { menu-item ?item:* } => { }
  { include   ?item:* } => { }
  { separator ?item:* } => { }
  { separator } => { }
end macro command-table-variable-definer;
|#

(defmacro define-command-table-menu (name &body items)
  `(progn
     ,@(loop for (kind . args) in items collect
         (ecase kind
           ; The decorator cases
           ((:command-table :menu :command) `(add-command ,name ,@args))
           ; The 'menu-item' cases
           (:menu-item
            (destructuring-bind (label command &rest options) args
              (let ((type (getf options :type))
                    (options (copy-list options)))
                (remf options :type)
                `(add-command-table-menu-item ,name ,label ,type ,command ,@options))))
           ; The 'separator' cases
           (:separator `(add-command-table-menu-item ,name ,(first args) 'menu-separator nil))
           ; The 'include' cases
           (:include `(add-command-table-menu-item ,name ,(second args) 'menu-separator ,(first args)))
           ; Fall-through...
           ((:inherit-menu :resource-id) nil)))))
 ; We use these secondary patterns instead of '?label:expression' in order
 ; to prevent the whole '"label" of <type> = command' input from matching
 ;; In CL, :TYPE is an explicit keyword and class/initarg lists use LIST.

(defgeneric add-command-table-menu-item (table label type object &rest keys &key &allow-other-keys))
(defgeneric install-inherited-menus (table inherit-menu))

(defun make-command-table (&key name inherit-from inherit-menu resource-id)
  (make-instance 'standard-command-table :name name :inherit-from inherit-from
                 :inherit-menu inherit-menu :resource-id resource-id))

(defmethod initialize-instance :after ((table command-table) &key inherit-from inherit-menu)
  (setf (command-table-inherit-from table) inherit-from)
  (when inherit-menu (install-inherited-menus table inherit-menu))
  (setf (gethash (command-table-name table) *command-tables*) table))

(defmethod install-inherited-menus ((table command-table) inherit-menu)
  (check-type inherit-menu (or (member t :menu :accelerators) list))
  (dolist (parent (command-table-inherit-from table))
    (when (or (not (listp inherit-menu)) (member parent inherit-menu))
      (dolist (item (command-table-menu parent))
        (let ((label (decorator-label item))
              (accelerator (decorator-accelerator item))
              (mnemonic (decorator-mnemonic item)))
          (case inherit-menu
            (:menu (setf accelerator nil mnemonic nil))
            (:accelerators (setf label nil)))
          (apply #'add-command-table-menu-item table label (decorator-type item)
                 (decorator-object item) :accelerator accelerator :mnemonic mnemonic
                 :errorp nil (decorator-options item)))))))

(defun remove-command-table (table)
  ; This could hack inheritance, too...
  (let ((name (command-table-name table)))
    (when (eq table (find-command-table name)) (remhash name *command-tables*))))

; The global command table
; Things like the Mouse-Right (menu) translator live here.
(defvar *global-command-table* (make-command-table :name :global-command-table))

; CLIM's general "user" command table
(defvar *user-command-table*
  (make-command-table :name :user-command-table :inherit-from (list *global-command-table*)))


;/ Inheritance

;--- This should be more careful to hit each command table only once
;--- (see the new version in CLIM for how to do this)
(defun do-command-table-inheritance (function table &key (do-inherited t))
  "Visit TABLE first, then its parents depth-first in declared order, once each."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((visit (current)
               (unless (gethash current seen)
                 (setf (gethash current seen) t)
                 (funcall function current)
                 (when do-inherited (map nil #'visit (command-table-inherit-from current))))))
      (visit table))))

(defun command-present-p (table command)
  "Return the local command name or T for an unnamed command, NIL if absent."
  (gethash command (command-table-commands table)))

(defun command-accessible-p (table command)
  "Return the first table directly containing COMMAND, or NIL."
  (do-command-table-inheritance
   (lambda (owner) (when (command-present-p owner command)
                     (return-from command-accessible-p owner))) table))

;/ Adding and removing commands

(defgeneric add-command (table command &key label name menu image accelerator mnemonic resource-id errorp))
(defgeneric remove-command (table command))
(defgeneric do-command-table-commands (function table &key do-inherited))
(defgeneric find-command (table name &key do-inherited))
(defgeneric remove-command-table-menu-item (table label))
(defgeneric label-equal-p (s1 s2))

(defmethod add-command ((table command-table) command
                        &key label name menu image (accelerator nil accelerator-p)
                          (mnemonic nil mnemonic-p) resource-id (errorp t))
  (let* ((label (or label name))                ; for compatibility
         (menu-label (if (consp menu) (first menu) menu))
         (menu-options (when (consp menu) (rest menu))))
    (check-type label (or null string))
    (check-type menu-label (or null string))
    (when (and errorp (command-present-p table command))
      (cerror "Remove the command and proceed" "Duplicate command ~S." command))
    (let ((old (and label (find-command table label :do-inherited nil))))
      (when (and old errorp (not (eq old command))) (error "Duplicate command name ~S." label))
      (when (and errorp menu-label
                 (find menu-label (command-table-menu table) :key #'decorator-label :test #'label-equal-p))
        (error "Duplicate menu label ~S." menu-label))
      (when old (remove-command table old))
      (when (command-present-p table command) (remove-command table command))
      (setf (gethash command (command-table-commands table)) (or label t))
      (when label (add-command-line-name table command label))
      (when (or menu accelerator mnemonic)
        (apply #'add-command-table-menu-item table menu-label nil command
               :image (or image (getf menu-options :image))
               :accelerator (if accelerator-p accelerator (getf menu-options :accelerator))
               :mnemonic (if mnemonic-p mnemonic (getf menu-options :mnemonic))
               :resource-id (or resource-id (getf menu-options :resource-id))
               :errorp nil menu-options))
      command)))

(defmethod add-command ((table command-table) (decorator command-decorator)
                        &key label name menu image
                          (accelerator (decorator-accelerator decorator))
                          (mnemonic (decorator-mnemonic decorator)) resource-id (errorp t))
  (declare (ignore menu))
  (apply #'add-command-table-menu-item table (or label name (decorator-label decorator))
         (decorator-type decorator) (decorator-object decorator)
         :image (or image (decorator-image decorator))
         :accelerator accelerator :mnemonic mnemonic
         :resource-id (or resource-id (decorator-resource-id decorator))
         :documentation (decorator-documentation decorator)
         :errorp errorp (decorator-options decorator)))


(defmethod remove-command ((table command-table) command)
  ; Remove old command names
  #| let names = command-table.%command-line-names;
     block (break)
       while (names)
         let index = find-key(names, method (entry) second(entry) = command end);
         case
           index =>
             names := remove-at!(names, index);
             inc!(*completion-cache-tick*);
           otherwise =>
             break()
         end
       end
     end; |#
  ; // Remove old menu items
  (setf (command-table-menu table)
        (remove-if (lambda (item)
                     (and (member (decorator-type item) '(command function))
                          (eq (decorator-object item) command)))
                   (command-table-menu table)))
  (when (typep table 'standard-command-table)
    (let ((names (copy-seq (%command-line-names table))))
      (dolist (entry names)
        (when (eq (second entry) command)
          (remove-command-line-name table (first entry))))))
  (remhash command (command-table-commands table)))

(defmethod remove-command ((table command-table) (decorator command-decorator))
  (remove-command table (decorator-object decorator)))

#|
define method remove-command-entirely (command :: <command-oid>) => ()
  for (command-table in *command-tables*)
    remove-command(command-table, command)
  end
end method remove-command-entirely;
|#

(defmethod do-command-table-commands (function (table command-table) &key do-inherited)
  (do-command-table-inheritance
   (lambda (owner)
     (maphash (lambda (command name) (declare (ignore name)) (funcall function command owner))
              (command-table-commands owner)))
   table :do-inherited do-inherited))

(defmethod find-command ((table command-table) name &key (do-inherited t))
  "Look up a case-insensitive command-line name. Return command and owning table."
  (do-command-table-commands
   (lambda (command owner)
     (let ((label (command-present-p owner command)))
       (when (and (stringp label) (string-equal name label))
         (return-from find-command (values command owner)))))
   table :do-inherited do-inherited))


;/ Command table menus

; The radio box and check box types are a bit odd:
;  add-command-table-menu-item
;    (command-table, symbol, <radio-box>, #t,        ;or <check-box>
;     items: #[#["True", #t], #["False", #f]],
;     label-key: first, value-key: second,
;     callback: method (g) format-out("Value changed to %=", gadget-value(g)) end)
(defmethod add-command-table-menu-item
    ((table command-table) label type object &rest keys
     &key documentation (after :end) accelerator mnemonic resource-id image (errorp t)
       text-style items label-key value-key test callback update-callback &allow-other-keys)
  (declare (ignore text-style items label-key value-key test callback update-callback))
  (let* ((type (or type
                   (etypecase object
                     (function 'function)       ; menu-item "New"  = new-file
                     (command 'command)         ; menu-item "New"  = make(<command>, function: new-file)
                     (command-table 'command-table) ; menu-item "File" = *file-command-table*
                     ((or class symbol) 'command) ; menu-item "New"  = <new-file-command>
                     (cons 'command))))         ; menu-item "New"  = (<file-command>, new?: #t)
         (menu (command-table-menu table))
         (old (find label menu :key #'decorator-label :test #'label-equal-p)))
    (if (member type '(command function command-table))
        (check-type label (or null string))
        (check-type label (or string symbol)))
    (check-type documentation (or null string))
    (when old
      (when errorp
        (cerror "Remove the menu item and proceed" "Duplicate menu label ~S." label))
      (setf menu (remove old menu)))
    (setf (%accelerators table) nil)                ; decache
    (let* ((options (loop for (key value) on keys by #'cddr
                          unless (member key '(:after :accelerator :mnemonic :errorp))
                            append (list key value)))
           (decorator (make-instance 'command-decorator
                         :object object :type type :label label :image image
                         :options options :accelerator accelerator :mnemonic mnemonic
                         :documentation documentation :resource-id resource-id)))
      (case after
        (:start (push decorator menu))
        ((:end nil) (setf menu (append menu (list decorator))))
        (:sort
         (setf menu (stable-sort (append menu (list decorator))
                                 (lambda (x y) (and y (or (not x) (string-lessp x y))))
                                 :key #'decorator-label)))
        (otherwise
         (check-type after string)
         (let ((tail (member after menu :test #'label-equal-p :key #'decorator-label)))
           (unless tail (error "There is no menu item named ~S for 'after:'" after))
           (setf menu (append (ldiff menu (cdr tail)) (list decorator) (cdr tail))))))
      ; Might have done something destructive above, so be careful
      (setf (command-table-menu table) menu)
      ; Now that the command is accessible via a menu (or accelerator),
      ; make sure that we've really imported it
      (when (member type '(command function))
        (unless (command-present-p table object)
          (setf (gethash object (command-table-commands table)) t)))
      decorator)))

(defmethod remove-command-table-menu-item ((table command-table) label)
  (let* ((menu (command-table-menu table))
         (item (find label menu :key #'decorator-label :test #'label-equal-p)))
    (when item
      ;--- Is it right for this to remove the whole item even
      ;--- if there is still a keystroke accelerator?
      (setf (command-table-menu table) (remove item menu))
      (setf (%accelerators table) nil))))        ; decache

(defun do-command-table-menu-items (function table &key label name do-inherited)
  (let ((label (or label name)))                ; for compatibility
    (do-command-table-inheritance
     (lambda (owner)
       (dolist (item (command-table-menu owner))
         (when (or (not label) (label-equal-p label (decorator-label item)))
           (funcall function item owner))))
     table :do-inherited do-inherited)))

; Starting from the given command table, calls 'function' on all
; of the commands in the command table's menu and all its sub-menus
(defun do-command-table-menu-commands (function table)
  (labels ((visit (current ancestors)
             (unless (member current ancestors)
               (dolist (item (command-table-menu current))
                 (let ((object (decorator-object item)))
                   (case (decorator-type item)
                     ((command function) (funcall function object current))
                     ((command-table menu-separator)
                      (when (command-table-p object) (visit object (cons current ancestors))))))))))
    (visit table nil)))

; Menu labels can be #f, but we don't want that to match the string "#f"
(defmethod label-equal-p (s1 s2)
  (and s1 s2
       (if (or (symbolp s1) (symbolp s2))
           (eq s1 s2)
           (string-equal s1 s2))))


;/ Command menu bars and tool bars

(defgeneric make-command-menu-bar (framem frame &key command-table))
(defgeneric make-menus-from-command-table
    (command-table frame framem &key label))
(defgeneric make-menu-from-command-table-menu
    (decorators frame framem &key owner command-table label documentation resource-id
                                mnemonic item-callback use-accelerators-p))
(defgeneric make-command-tool-bar (framem frame &key command-table))

(defun call-with-optional-frame-manager (framem function)
  (if framem
      (with-frame-manager (framem) (funcall function))
      (funcall function)))

(defun decorator-kind (decorator)
  (let ((type (decorator-type decorator)))
    (cond ((and (typep type 'class) (class-name type))
           (decorator-kind-name (class-name type)))
          ((symbolp type) (decorator-kind-name type))
          (t type))))

(defun decorator-kind-name (type)
  (case type
    ((menu-separator separator) 'separator)
    ((push-menu-box push-box) 'push-box)
    ((radio-menu-box radio-box) 'radio-box)
    ((check-menu-box check-box) 'check-box)
    (otherwise type)))

(defmethod make-command-menu-bar
    (framem (frame simple-frame) &key (command-table (frame-command-table frame)))
  (when command-table
    (call-with-optional-frame-manager
     framem
     (lambda ()
       (let ((menus (make-menus-from-command-table command-table frame framem)))
         (when (plusp (length menus))
           (make-instance 'menu-bar :children menus)))))))

;---*** If the command table has a resource ID, do we skip all this?
(defmethod make-menus-from-command-table
    ((command-table command-table) frame framem &key (label "Misc"))
  (let ((misc-items nil) (menus nil))
    (dolist (decorator (command-table-menu command-table))
      (case (decorator-kind decorator)
        (command-table
         (let ((comtab (decorator-object decorator)))
           (push (make-menu-from-command-table-menu
                  (command-table-menu comtab) frame framem
                  :label (decorator-label decorator)
                  :mnemonic (decorator-mnemonic decorator)
                  :documentation (decorator-documentation decorator)
                  :resource-id (decorator-resource-id decorator)
                  :command-table comtab :use-accelerators-p t)
                 menus)))
        (menu
         ; Call the menu creation function to create the menu contents
         (push (make-instance 'menu
                              :children (funcall (decorator-object decorator) frame)
                              :label (decorator-label decorator)
                              :mnemonic (decorator-mnemonic decorator)
                              :documentation (decorator-documentation decorator)
                              :resource-id (decorator-resource-id decorator))
               menus))
        (otherwise (push decorator misc-items))))
    (when misc-items
      (push (make-menu-from-command-table-menu
             (nreverse misc-items) frame framem :label label :use-accelerators-p t)
            menus))
    (coerce (nreverse menus) 'vector)))

(defmethod make-menu-from-command-table-menu
    ((decorators sequence) frame framem
     &key owner command-table label documentation resource-id
          (mnemonic nil mnemonic-p) (item-callback nil item-callback-p)
          (use-accelerators-p nil))
  (let ((menu-items nil))
    (call-with-optional-frame-manager
     framem
     (lambda ()
       (labels ((button-for-command (decorator)
                  (let ((command (decorator-object decorator)))
                    (multiple-value-bind (callback command) (callback-for-command command)
                      (make-menu-button
                       :selection-mode :none
                       :command command
                       :label (decorator-label decorator)
                       :value command
                       :accelerator (and use-accelerators-p
                                         (decorator-accelerator decorator))
                       :mnemonic (decorator-mnemonic decorator)
                       :documentation (decorator-documentation decorator)
                       :resource-id (decorator-resource-id decorator)
                       :enabled (or (not frame) (command-enabled-p command frame))
                       :activate-callback (if item-callback-p item-callback callback)))))
                (menu-for-command-table (decorator)
                  (let ((comtab (decorator-object decorator)))
                    (make-menu-from-command-table-menu
                     (command-table-menu comtab) frame framem
                     :label (decorator-label decorator)
                     :mnemonic (decorator-mnemonic decorator)
                     :documentation (decorator-documentation decorator)
                     :resource-id (decorator-resource-id decorator)
                     :command-table comtab :use-accelerators-p use-accelerators-p)))
                ; Example:
                ;  add-command-table-menu-item
                ;    (command-table, symbol, <radio-box>, #f,
                ;     items: #[#["Direct methods", #f], #["All methods", #t]],
                ;     label-key: first, value-key: second,
                ;     callback: method (g) sheet-frame(g).all-methods? := gadget-value(g) end)
                (component-for-box (decorator selection-mode)
                  (let* ((options (decorator-options decorator))
                         (items (getf options :items #()))
                         (callback (getf options :callback))
                         (label-key (or (getf options :label-key)
                                        #'collection-gadget-default-label-key))
                         (value-key (or (getf options :value-key)
                                        #'collection-gadget-default-value-key))
                         (test (or (getf options :test) #'eq))
                         (update-callback (getf options :update-callback)))
                    (apply #'make-menu-box-pane
                           :command callback
                           :items items
                           :selection-mode selection-mode
                           :resource-id (decorator-resource-id decorator)
                           :value (decorator-object decorator)
                           :label-key label-key :value-key value-key :test test
                           :update-callback update-callback
                           (if (eq selection-mode :none)
                               (list :activate-callback callback)
                               (list :value-changed-callback callback)))))
                (collect-buttons (buttons)
                  (dolist (button (nreverse buttons)) (push button menu-items)))
                (do-decorators (decorators)
                  (let ((buttons nil))
                    (dolist (decorator decorators)
                      (case (decorator-kind decorator)
                        ((function command)
                         (push (button-for-command decorator) buttons))
                        (command-table
                         (push (menu-for-command-table decorator) buttons))
                        (menu
                         ; Call the menu creation function to create the menu contents
                         (push (make-instance 'menu
                                              :children (funcall (decorator-object decorator) frame)
                                              :label (decorator-label decorator)
                                              :mnemonic (decorator-mnemonic decorator)
                                              :documentation (decorator-documentation decorator)
                                              :resource-id (decorator-resource-id decorator))
                               buttons))
                        (separator
                         (collect-buttons buttons)
                         (setf buttons nil)
                         (push (make-instance 'menu-separator) menu-items)
                         ; If the separator specifies a command table, that means we
                         ; should "inline" it in the current menu right after the separator
                         (when (command-table-p (decorator-object decorator))
                           (do-decorators (command-table-menu (decorator-object decorator)))))
                        (radio-box
                         (collect-buttons buttons) (setf buttons nil)
                         (push (component-for-box decorator :single) menu-items))
                        (check-box
                         (collect-buttons buttons) (setf buttons nil)
                         (push (component-for-box decorator :multiple) menu-items))
                        (push-box
                         (collect-buttons buttons) (setf buttons nil)
                         (push (component-for-box decorator :none) menu-items))))
                    ; No need to group the last buttons...
                    (collect-buttons buttons))))
         (do-decorators decorators))))
    (make-instance 'menu
                   :owner owner :label label :command command-table
                   :mnemonic (and mnemonic-p mnemonic)
                   :documentation documentation :resource-id resource-id
                   :children (nreverse menu-items))))


(defmethod make-command-tool-bar
    (framem (frame simple-frame) &key (command-table (frame-command-table frame)))
  (when command-table
    ; An alist of #[command-table buttons]
    ; We do this in order to flatten out any command table inheritance,
    ; since tool bars are not hierarchical
    (let ((comtab-buttons nil))
      (call-with-optional-frame-manager
       framem
       (lambda ()
         (labels ((button-for-command (decorator)
                    (let ((command (decorator-object decorator)))
                      (multiple-value-bind (callback command) (callback-for-command command)
                        (make-button
                         :selection-mode :none :command command :value command
                         :label (decorator-image decorator)
                         :accelerator (decorator-accelerator decorator)
                         :mnemonic (decorator-mnemonic decorator)
                         ; The documentation is typically used as a "tool tip",
                         ; so we use the item's label instead of the item's
                         ; documentation since it looks so much better
                         :documentation (decorator-label decorator)
                         :enabled (or (not frame) (command-enabled-p command frame))
                         :activate-callback callback))))
                  (component-for-box (decorator selection-mode)
                    (let* ((options (decorator-options decorator))
                           (items (getf options :items #()))
                           (callback (getf options :callback))
                           (label-key (or (getf options :label-key)
                                          #'collection-gadget-default-label-key))
                           (value-key (or (getf options :value-key)
                                          #'collection-gadget-default-value-key))
                           (test (or (getf options :test) #'eq)))
                      (make-instance
                       (ecase selection-mode
                         (:none 'push-box-pane) (:single 'radio-box-pane) (:multiple 'check-box-pane))
                       :command callback :items items :selection-mode selection-mode
                       :resource-id (decorator-resource-id decorator)
                       :value (decorator-object decorator) :label-key label-key
                       :value-key value-key :test test
                       :activate-callback (and (eq selection-mode :none) callback)
                       :value-changed-callback (and (not (eq selection-mode :none)) callback))))
                  (collect-buttons (table)
                    (let ((entry (assoc table comtab-buttons)))
                      (unless entry                ; do each command table only once
                        (let ((buttons nil))
                          (setf entry (list table nil))
                          (push entry comtab-buttons)
                          (dolist (decorator (command-table-menu table))
                            (case (decorator-kind decorator)
                              ((function command)
                               (when (decorator-image decorator)
                                 (push (button-for-command decorator) buttons)))
                              (command-table (collect-buttons (decorator-object decorator)))
                              (menu (error "Menus not supported in command-table tool bars"))
                              (separator
                               (when (command-table-p (decorator-object decorator))
                                 (collect-buttons (decorator-object decorator))))
                              ((radio-box check-box push-box)
                               (when (decorator-image decorator)
                                 (push (component-for-box
                                        decorator
                                        (case (decorator-kind decorator)
                                          (radio-box :single) (check-box :multiple)
                                          (push-box :none)))
                                       buttons)))))
                          (setf (second entry) (nreverse buttons)))))))
           (collect-buttons command-table))))
      ; Each command table gets its own closely spaced vbox
      (let ((boxes (loop for entry in (nreverse comtab-buttons)
                         for buttons = (second entry)
                         when buttons collect
                         (make-instance 'row-layout :children buttons :x-spacing 0))))
        ; Now make the tool bar with a little space between vboxes
        (when boxes
          (make-instance 'tool-bar-pane
                         :child (make-instance 'row-layout :children boxes :x-spacing 2)))))))


(defgeneric do-frame-commands
    (function frame &key test menu-bar-p tool-bar-p owned-menus-p))
(defmethod do-frame-commands
    (function (frame frame) &key (test #'identity) (menu-bar-p t)
                                  (tool-bar-p t) (owned-menus-p t))
  (labels ((maybe-do-sheet-command (sheet)
             (when (typep sheet 'gadget)
               (let ((command (gadget-command sheet)))
                 (when (and command (funcall test command))
                   (funcall function sheet command))))))
    (when menu-bar-p
      (let ((menu-bar (frame-menu-bar frame)))
        (when menu-bar (do-sheet-tree #'maybe-do-sheet-command menu-bar))))
    (when tool-bar-p
      (let ((tool-bar (frame-tool-bar frame)))
        (when tool-bar (do-sheet-tree #'maybe-do-sheet-command tool-bar))))
    (when owned-menus-p
      (map nil (lambda (menu) (do-sheet-tree #'maybe-do-sheet-command menu))
           (copy-seq (frame-owned-menus frame)))))
  (values))

; Map over all gadgets corresponding to a command.  Command might be a
; command, a command function, or even a command table.  Note that this
; won't find sub-menus that were added with a type of <menu>.
(defgeneric do-command-menu-gadgets
    (function frame command &key menu-bar-p tool-bar-p owned-menus-p))
(defmethod do-command-menu-gadgets
    (function (frame frame) command &key (menu-bar-p t) (tool-bar-p t)
                                      (owned-menus-p t))
  (do-frame-commands
   (lambda (gadget gcommand)
     (when (or (equal gcommand command)
               (and (typep gcommand 'functional-command)
                    (equal (command-function gcommand) command))
               (and (or (typep command 'class) (symbolp command))
                    (or (and (or (typep gcommand 'class) (symbolp gcommand))
                             (subtypep gcommand command))
                        (and (consp gcommand) (subtypep (car gcommand) command)))))
       (funcall function gadget)))
   frame :menu-bar-p menu-bar-p :tool-bar-p tool-bar-p :owned-menus-p owned-menus-p))


;/ Keystroke accelerators

(defparameter +command-gesture-modifiers+ '(:shift :control :alt :meta :super :hyper))

(defun normalize-command-gesture (gesture)
  "Return a canonical accelerator without changing its public stored form.
Modifiers are ordered and aliases folded; character keys compare case-insensitively."
  (let* ((items (if (listp gesture) gesture (list gesture)))
         (key (car (last items)))
         (modifiers (butlast items)))
    (when (characterp key) (setf key (char-downcase key)))
    (setf modifiers
          (remove-duplicates
           (mapcar (lambda (modifier)
                     (case modifier
                       ((:ctrl :control) :control)
                       ((:option :alt) :alt)
                       ((:m :meta) :meta)
                       ((:s :shift) :shift)
                       (otherwise modifier))) modifiers)
           :test #'eq))
    (let ((ordered (remove-if-not (lambda (modifier) (member modifier modifiers))
                                  +command-gesture-modifiers+))
          (unknown (remove-if (lambda (modifier)
                                (member modifier +command-gesture-modifiers+))
                              modifiers)))
      (if (or ordered unknown)
          (append ordered unknown (list key))
          key))))

(defun do-command-table-accelerators (function table &key accelerator do-inherited)
  "Call FUNCTION with each matching decorator and its owner in menu order."
  (let ((accelerator (and accelerator (normalize-command-gesture accelerator))))
    (do-command-table-menu-items
     (lambda (item owner)
       (let ((key (decorator-accelerator item)))
         (when (and key (or (not accelerator)
                            (equal (normalize-command-gesture key) accelerator)))
           (funcall function item owner))))
     table :do-inherited do-inherited)))

(defun command-table-accelerators (table)
  (or (%accelerators table)
      (setf (%accelerators table)
            (coerce (remove nil (mapcar #'decorator-accelerator (command-table-menu table))) 'vector))))

(defun find-command-by-accelerator (table accelerator &key (do-inherited t))
  "Return the first matching command and owner. Gesture keys compare with EQUAL."
  (when accelerator
    (do-command-table-accelerators
     (lambda (item owner)
       (when (member (decorator-type item) '(command function))
         (return-from find-command-by-accelerator (values (decorator-object item) owner))))
     table :accelerator accelerator :do-inherited do-inherited)))

(defun execute-accelerator (table accelerator &rest initargs)
  "Forward INITARGS to EXECUTE-COMMAND-TYPE on an enabled match; otherwise NIL."
  (let ((command (find-command-by-accelerator table accelerator))
        (server (getf initargs :server)))
    (when (and command
               (or (not (typep server 'frame))
                   (command-enabled-p command server)))
      (apply #'execute-command-type command initargs))))


;/ Stubs for command line names

(defgeneric add-command-line-name (command-table command command-name))

(defgeneric remove-command-line-name (command-table command-name))

(defgeneric do-command-line-names (function command-table &key label name do-inherited))
(defgeneric command-line-name-for-command (command command-table &key error-p))
(defgeneric command-table-completion-alist (command-table))

;;; Runnable CL storage for the operations whose original command-line layer
;;; remains quoted below. Names are sorted, case-insensitive (NAME, COMMAND)
;;; entries; the primary name in COMMAND-TABLE-COMMANDS is retained separately.
(defmethod add-command-line-name
    ((table command-table) command command-name)
  (check-type command-name string)
  (unless (typep table 'standard-command-table)
    (error "~S does not provide command-line-name storage" table))
  (let ((commands (command-table-commands table)))
    ; Make the command directly accessible in the command table, but
    ; don't change the primary name if there already is one
    (unless (stringp (gethash command commands))
      (setf (gethash command commands) command-name)))
  ;--- Use binary insertion on command line names (completion aarrays)
  (remove-command-line-name table command-name)
  (setf (%command-line-names table)
        (sort (copy-list (%command-line-names table)) #'string-lessp :key #'first))
  (push (list command-name command) (%command-line-names table))
  (setf (%command-line-names table)
        (sort (%command-line-names table) #'string-lessp :key #'first))
  (incf *completion-cache-tick*)
  command-name)

(defmethod remove-command-line-name ((table command-table) command-name)
  ;--- Use binary deletion on command line names (completion aarrays)
  (when (typep table 'standard-command-table)
    (let* ((names (%command-line-names table))
           (entry (find command-name names :key #'first :test #'string-equal)))
      (when entry
        (let ((command (second entry))
              (commands (command-table-commands table)))
          (when (string-equal command-name (gethash command commands))
            ; Remove the primary command-line name for this command,
            ; but don't claim that the command does not exist
            (setf (gethash command commands) t)))
        (setf (%command-line-names table) (remove entry names))
        (incf *completion-cache-tick*)
        command-name))))

(defmethod do-command-line-names
    (function (table command-table) &key label name (do-inherited nil))
  (let ((label (or label name)))                ; for compatibility
    (do-command-table-inheritance
     (lambda (comtab)
       (when (typep comtab 'standard-command-table)
         (dolist (entry (%command-line-names comtab))
           (when (or (not label) (string-equal (first entry) label))
             (funcall function (first entry) (second entry) comtab)))))
     table :do-inherited do-inherited))
  (values))

(defun command-name-from-command (command)
  (let ((name (typecase command
                (symbol command)
                (class (class-name command))
                (command (class-name (class-of command)))
                (otherwise (return-from command-name-from-command nil)))))
    (and name (string-capitalize (substitute #\Space #\- (string-downcase (symbol-name name)))))))

(defmethod command-line-name-for-command
    (command (table command-table) &key (error-p t))
  (do-command-table-inheritance
   (lambda (comtab)
     (let ((name (gethash command (command-table-commands comtab))))
       (when (stringp name) (return-from command-line-name-for-command name))))
   table :do-inherited t)
  (case error-p
    ((nil) nil)
    (:create
     ;---*** this can't work
     (command-name-from-command command))
    (otherwise
     (error "The command ~S has no command line name in ~S" command table))))

(defmethod command-table-completion-alist ((table command-table))
  (when (and (typep table 'standard-command-table)
             (or (not (%completion-alist table))
                 (> *completion-cache-tick* (%completion-alist-tick table))))
    (let ((entries nil))
      (do-command-table-inheritance
       (lambda (comtab)
         (when (typep comtab 'standard-command-table)
           (dolist (entry (%command-line-names comtab)) (push entry entries))))
       table :do-inherited t)
      (setf (%completion-alist table)
            (coerce (sort (remove-duplicates entries :test #'eq :key #'second)
                          #'string-lessp :key #'first)
                    'vector)
            (%completion-alist-tick table) *completion-cache-tick*)))
  (or (and (typep table 'standard-command-table) (%completion-alist table)) #()))

#|
//--- All of this belongs in a command-line layer

define variable *completion-cache-tick*  :: <integer> = 0;

define method add-command-line-name
    (command-table :: <standard-command-table>, command :: <command-oid>, command-name) => ()
  let commands = command-table-commands(command-table);
  // Make the command directly accessible in the command table, but
  // don't change the primary name if there already is one
  unless (instance?(gethash(commands, command), <string>))
    gethash(commands, command) := command-name
  end;
  //--- Use binary insertion on command line names (completion aarrays)
  remove-command-line-name(command-table, command-name);
  let names
    = command-table.%command-line-names
      | (command-table.%command-line-names := make(<stretchy-vector>));
  add!(names, list(command-name, command));
  command-table.%command-line-names
    := sort!(names,
             test: method (x, y)
                     string-less?(first(x), first(y))
                   end);
  inc!(*completion-cache-tick*)
end method add-command-line-name;

define method remove-command-line-name
    (command-table :: <standard-command-table>, command-name) => ()
  //--- Use binary deletion on command line names (completion aarrays)
  let names = command-table.%command-line-names;
  let index = names
              & find-key(names,
                         method (entry) string-equal?(first(entry), command-name) end);
  when (index)
    let command = second(command-table.names[index]);
    let commands = command-table-commands(command-table);
    when (string-equal?(command-name, gethash(commands, command)))
      // Remove the primary command-line name for this command,
      // but don't claim that the command does not exist
      gethash(commands, command) := #t
    end;
    remove-at!(names, index);
    inc!(*completion-cache-tick*)
  end
end method remove-command-line-name;

define method do-command-line-names
    (function :: <function>, command-table :: <standard-command-table>,
     #key label, name, do-inherited? = #f) => ()
  dynamic-extent(function);
  let label = label | name;                // for compatibility
  do-command-table-inheritance
    (method (comtab)
       let names = command-table.%command-line-names;
       when (names)
         for (entry in names)
           when (~label
                 | method (entry) string-equal?(first(entry), label))
             function(first(entry), second(entry), comtab)
           end
         end
       end
     end method,
     command-table,
     do-inherited?: do-inherited?)
end method do-command-line-names;

define method command-line-name-for-command
    (command, command-table :: <standard-command-table>, #key error? = #t)
 => (command-name)
  block (return)
    do-command-table-inheritance
      (method (comtab)
         let command-name = gethash(command-table-commands(comtab), command);
         when (instance?(command-name, <string>))
           return(command-name)
         end
       end method,
       command-table);
    select (error?)
      #f => #f;
      #"create" => command-name-from-command(command);        //---*** this can't work
      otherwise =>
        error("The command %= has no command line name in %=", command, command-table)
    end
  end
end method command-line-name-for-command;

define method command-table-completion-alist
    (command-table :: <standard-command-table>) => (alist :: <vector>)
  when (~command-table.%completion-alist
        | (*completion-cache-tick* > command-table.%completion-alist-tick))
    command-table.%completion-alist := make(<stretchy-vector>);
    do-command-table-inheritance
      (method (comtab)
         let names = command-table.%command-line-names;
         when (names)
           for (entry in names)
             add!(command-table.%completion-alist, entry)
           end
         end
       end method,
       command-table);
    command-table.%completion-alist
      := remove-duplicates!(command-table.%completion-alist,
                            test: method (x, y) second(x) == second(y) end);
    command-table.%completion-alist
      := sort!(command-table.%completion-alist,
               test: method (x, y) string-less?(first(x), first(y)) end);
    command-table.%completion-alist-tick := *completion-cache-tick*
  end;
  command-table.%completion-alist
end command-table-completion-alist;
|#


; /// Stubs for presentation translators

(defgeneric presentation-translator-name (translator))
(defgeneric add-presentation-translator (command-table translator &key errorp))

(defgeneric remove-presentation-translator (command-table translator-name))

(defgeneric do-presentation-translators (function command-table &key name do-inherited))

;;; Command tables own translator registration even though translator lookup is
;;; implemented by the presentation layer. Registration is inheritance-safe and
;;; invalidates both local and global lookup caches.
(defmethod add-presentation-translator
    ((table command-table) translator &key (errorp t))
  (let ((name (presentation-translator-name translator)))
    (unless (typep table 'standard-command-table)
      (error "~S does not provide presentation-translator storage" table))
    (let* ((translators (command-table-translators table))
           (old (find name translators :key #'presentation-translator-name :test #'eq)))
      (when (and old errorp)
        (cerror "Remove the translator and proceed"
                "The translator ~S is already present in ~S" name table))
      (if old
          (setf (command-table-translators table)
                (mapcar (lambda (entry) (if (eq entry old) translator entry)) translators))
          (setf (command-table-translators table) (append translators (list translator)))))
    ; Maybe one day we'll do incremental updating of the cache.  That day
    ; is not today.
    (clrhash (%translators-cache table))
    (incf *translators-cache-tick*)
    translator))

(defmethod remove-presentation-translator ((table command-table) translator-name)
  (when (typep table 'standard-command-table)
    (let* ((translators (command-table-translators table))
           (translator (if (symbolp translator-name)
                           (find translator-name translators
                                 :key #'presentation-translator-name :test #'eq)
                           translator-name)))
      (when (and translator (member translator translators))
        (setf (command-table-translators table) (remove translator translators))
        (clrhash (%translators-cache table))
        (incf *translators-cache-tick*)
        translator))))

(defmethod do-presentation-translators
    (function (table command-table) &key name (do-inherited nil))
  (do-command-table-inheritance
   (lambda (comtab)
     (when (typep comtab 'standard-command-table)
       (dolist (translator (command-table-translators comtab))
         (when (or (not name) (eq (presentation-translator-name translator) name))
           (funcall function translator comtab)))))
   table :do-inherited do-inherited)
  (values))

(defun remove-presentation-translator-entirely (name)
  (maphash (lambda (table-name table)
             (declare (ignore table-name))
             (remove-presentation-translator table name))
           *command-tables*)
  (values))

(defun clear-presentation-translator-caches ()
  (maphash (lambda (name table)
             (declare (ignore name))
             (when (typep table 'standard-command-table)
               (clrhash (%translators-cache table))))
           *command-tables*)
  (incf *translators-cache-tick*)
  (values))

#|
//--- All of this belongs in a presentation layer

define variable *translators-cache-tick* :: <integer> = 0;

define method add-presentation-translator
    (command-table :: <standard-command-table>, translator,
     #key error? = #t) => ()
  let translator-name = presentation-translator-name(translator);
  let translators
    = command-table-translators(command-table)
      | (command-table-translators(command-table) := make(<stretchy-vector>));
  let place
    = find-key(translators,
               method (entry) presentation-translator-name(entry) == translator-name end);
  case
    place =>
      when (error?)
        cerror("Remove the translator and proceed",
               "The translator %= is already present in %=",
               presentation-translator-name(translator), command-table)
      end;
      translators[place] := translator;
    otherwise =>
      add!(translators, translator)
  end;
  // Maybe one day we'll do incremental updating of the cache.  That day
  // is not today.
  inc!(*translators-cache-tick*)
end method add-presentation-translator;

define method remove-presentation-translator
    (command-table :: <standard-command-table>, translator-name) => ()
  let translators = command-table-translators(command-table);
  when (translators)
    let translator
      = if (instance?(translator-name, <symbol>))
          find-element(command-table-translators(comtab),
                       method (entry)
                         presentation-translator-name(entry) == translator-name
                       end)
        else
          translator-name
        end;
    remove!(translators, translator);
    inc!(*translators-cache-tick*)
  end
end method remove-presentation-translator;

define method do-presentation-translators
    (function :: <function>, command-table :: <standard-command-table>,
     #key name, do-inherited? = #f) => ()
  dynamic-extent(function);
  do-command-table-inheritance
    (method (comtab)
       let translators = command-table-translators(comtab);
       when (translators)
         for (translator in translators)
           when (~name
                 | translator-name(translator) == name)
             function(translator, comtab)
           end
         end
       end
     end method,
     command-table,
     do-inherited?: do-inherited?)
end method do-presentation-translators;

define method remove-presentation-translator-entirely (name) => ()
  for (command-table in *command-tables*)
    remove-presentation-translator(command-table, name)
  end
end method remove-presentation-translator-entirely;

define method clear-presentation-translator-caches () => ()
  for (command-table in *command-tables*)
    when (command-table.%translators-cache)
      remove-all-keys!(command-table.%translators-cache)
    end
  end;
  inc!(*translators-cache-tick*)
end method clear-presentation-translator-caches;
|#


; /// Simple command-defining macrology

#|
//---*** Not yet...

define sealed class <command-argument> (<object>)
  sealed slot command-argument-name, required-init-keyword: name:;
  sealed slot command-argument-type, required-init-keyword: type:;
  sealed slot command-argument-default = #f, init-keyword: default:;
  sealed slot command-argument-provide-default? = #t, init-keyword: provide-default?:;
  sealed slot command-argument-prompt = #f, init-keyword: prompt:;
end class <command-argument>;

define sealed domain make (singleton(<command-argument>));
define sealed domain initialize (<command-argument>);

// For example,
//   define command hardcopy-file
//       (file :: <locator>;
//        printer :: <printer> = $unsupplied, prompt: "printer";
//        copies :: <integer> = 1, prompt: "copies")
//       (command-table: *print-comtab*)
//     do-hardcopy-file(file, printer: printer, copies: copies)
//   end command hardcopy-file;
define macro command-definer
  { define command ?:name (?arguments:*) (#rest ?options:expression) ?:body end }
    => { define command-method ?name (?arguments) ?body end;
         define command-parser ?name (?arguments) (?options) end; }
end macro command-definer;

// Define the method for the command, discarding argument options
define macro command-method-definer
  { define command-method ?:name (?arguments:*) ?:body end }
    => { define method ?name (?arguments) ?body end }
 arguments:
  { } => { }
  // Map over semicolon-separated arguments, reducing each to a
  // parameter list entry.  When we get to the first argument that
  // has a default, insert '#key' into the parameter list
  { ?:variable = ?default:expression, #rest ?options:expression; ?key-arguments }
    => { #key ?variable = ?default, ?key-arguments }
  { ?argument; ... } => { ?argument, ... }
 key-arguments:
  { } => { }
  { ?key-argument; ... } => { ?key-argument, ... }
 argument:
  { ?:variable, #rest ?options:expression }
    => { ?variable }
 key-argument:
  { ?:variable = ?default:expression, #rest ?options:expression }
    => { ?variable = ?default }
end macro command-method-definer;

// Define the method for the command, discarding argument options
define macro command-parser-definer
  { define command-parser ?:name (?arguments:*) (#rest ?options:expression) end }
    => { install-command(?name, vector(?arguments), ?options) }
 arguments:
  { } => { }
  { ?argument; ... } => { ?argument, ... }
 argument:
  { ?:name :: ?type:expression = ?default:expression, #rest ?options:expression }
    => { make(<command-argument>,
              name: ?"name", type: ?type,
              default: ?default, ?options) }
  { ?:name :: ?type:expression, #rest ?options:expression }
    => { make(<command-argument>,
              name: ?"name", type: ?type,
              ?options) }
end macro command-parser-definer;

define method install-command
    (command, argument-info,
     #key command-table, name, menu, image,
          accelerator = $unsupplied, mnemonic = $unsupplied) => ()
  when (command-table)
    add-command(command-table, command,
                name: name, menu: menu,
                image: image,
                accelerator: accelerator, mnemonic: mnemonic,
                error?: #f)
  end
end method install-command;
|#
