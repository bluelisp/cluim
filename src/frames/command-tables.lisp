;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command tables

; Command table registry, maps command table names to command tables
(defparameter *command-tables* (make <table>) (declare (dylan-type *command-tables* <object-table>)))

; Command tables are a way of grouping a set of related command objects
; or "command functions" and providing user interfaces to the commands.
; Interaction styles include via pull-down menus, keystroke accelerators,
; direct manipulations (such as presentation translations and drag&drop),
; and command lines.
(defclass <standard-command-table> (<command-table>) ((dylan-slot
  ; A symbol that names the command table
  sealed constant slot command-table-name ,
    :required-init-keyword :name) (dylan-slot
  ; A sequence of command tables from which this one inherits
  sealed slot command-table-inherit-from ,
    :required-init-keyword :inherit-from ,
    :setter %inherit-from-setter) (dylan-slot
  ; A table of all the commands in this command table; the key is a
  ; <command-oid> object, the value is the command line name string
  ; or a boolean
  sealed slot command-table-commands :: <object-table> = make (<table>)) (dylan-slot
  ; This is a sequence of decorators used to build menu and tool bars, etc.
  sealed slot command-table-menu :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; A cache of all the keystroke accelerators for this command table
  sealed slot %accelerators = nil) (dylan-slot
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
  // A resource id for creating menus from this command table
  sealed constant slot command-table-resource-id = nil ,
    :init-keyword :resource-id)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-command-table>))
(define-domain initialize sealed <standard-command-table>)

(defmethod command-table-inherit-from-setter
    (inherit-from (command-table <standard-command-table>))
 (declare (dylan-results (command-tables <sequence>)))
  (unless (eq inherit-from (command-table-inherit-from command-table))
    (setf (%inherit-from command-table) inherit-from)
    #| command-table.%completion-alist := #f; |#
    #| when (command-table.%translators-cache)
         remove-all-keys!(command-table.%translators-cache)
       end |#
  )
  inherit-from)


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
(define-macro command-table-definer
  (dylan-brace define command-table ? : (name ? supers:*) ? options:* end)
    => (dylan-brace define command-table-variable ? (name ? supers) ? options end
         define command-table-menu ? (name ? supers) ? options end))

(define-macro command-table-variable-definer
  (dylan-brace define command-table-variable ? : (name ? supers:*) ? options:* end)
    => (dylan-brace define variable ? name :: (equal <standard-command-table>
           (apply make <command-table>
                   :name ? :|name|
                   :inherit-from (vector ? supers)
                   ? options)))
 :supers
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? super:* ...) => (dylan-brace ? super ...)
 :options
  (dylan-brace) => (dylan-brace (vector))
  (dylan-brace ? option:* ...) => (dylan-brace (concatenate ? option ...))
 :option
  (dylan-brace inherit-menu ? : expression) => (dylan-brace (vector :inherit-menu ? expression))
  (dylan-brace resource-id ? : expression) => (dylan-brace (vector :resource-id ? expression))
  (dylan-brace command-table ? : expression) => (dylan-brace (vector))
  (dylan-brace command ? : expression) => (dylan-brace (vector))
  (dylan-brace menu ? : expression) => (dylan-brace (vector))
  (dylan-brace menu-item ? item:*) => (dylan-brace (vector))
  (dylan-brace include ? item:*) => (dylan-brace (vector))
  (dylan-brace separator ? item:*) => (dylan-brace (vector))
  (dylan-brace separator) => (dylan-brace (vector)))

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

(define-macro command-table-menu-definer
  (dylan-brace define command-table-menu ? : (name ? supers:*) end)
    => (dylan-brace)
  ; The decorator cases
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      command-table ? decorator:expression
      ? more-items:*
    end)
    => (dylan-brace (add-command ? name ? decorator)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      menu ? decorator:expression
      ? more-items:*
    end)
    => (dylan-brace (add-command ? name ? decorator)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      command ? decorator:expression
      ? more-items:*
    end)
    => (dylan-brace (add-command ? name ? decorator)
         define command-table-menu ? (name ? supers) ? more-items end)
  ; The 'menu-item' cases
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      menu-item ? label of ? (equal type ?) command &rest ? options:expression
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label ? type ? command ? options)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      menu-item ? label of ? (equal type ?) command
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label ? type ? command)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      menu-item ? (equal label ?) command &rest ? options:expression
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label nil ? command ? options)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      menu-item ? (equal label ?) command
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label nil ? command)
         define command-table-menu ? (name ? supers) ? more-items end)
  ; The 'separator' cases
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      separator
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name nil <separator> nil)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      separator ? label
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label <separator> nil)
         define command-table-menu ? (name ? supers) ? more-items end)
  ; The 'include' cases
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      include ? command-table
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name nil <separator> ? command-table)
         define command-table-menu ? (name ? supers) ? more-items end)
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      include ? (equal label ?) command-table
      ? more-items:*
    end)
    => (dylan-brace (add-command-table-menu-item
           ? name ? label <separator> ? command-table)
         define command-table-menu ? (name ? supers) ? more-items end)
  ; Fall-through...
  (dylan-brace define command-table-menu ? : (name ? supers:*)
      ? non-menu-item:* ? more-items:*
    end)
    => (dylan-brace define command-table-menu ? (name ? supers) ? more-items end)
 ; We use these secondary patterns instead of '?label:expression' in order
 ; to prevent the whole '"label" of <type> = command' input from matching
 :label
  (dylan-brace ? : expression)
    => (dylan-brace ? expression)
 :type
  (dylan-brace ? : expression)
    => (dylan-brace ? expression)
 :command
  (dylan-brace (values ? class:expression &rest ? options:expression))
    => (dylan-brace (list ? class ? options))
  (dylan-brace ? : expression)
    => (dylan-brace ? expression)
 :command-table
  (dylan-brace ? : expression)
    => (dylan-brace ? expression))

(defmethod make
    ((class (eql <command-table>))
     &key name (inherit-from (vector)) (inherit-menu nil) (resource-id nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (command-table <standard-command-table>)))
  (let ((inherit-from (as <simple-vector> inherit-from))))
  (let ((command-table (make <standard-command-table>
           :name name
           :inherit-from inherit-from
           :resource-id resource-id))))
  (when inherit-menu
    (install-inherited-menus command-table inherit-menu))
  (setf (gethash *command-tables* name) command-table)
  command-table)

(defmethod install-inherited-menus
    ((command-table <standard-command-table>) inherit-menu) (declare (dylan-results))
  (check-type inherit-menu (type-union (one-of nil t :|menu| :|accelerators|) <list>))
  (loop for comtab in command-table-inherit-from (command-table) do
    (when (or (not (instance? inherit-menu <sequence>))
          (member? comtab inherit-menu))
      (let ((menu (command-table-menu comtab))))
      (when menu
        (loop for decorator :: <command-decorator> in menu do
          (let ((object (decorator-object decorator))))
          (let ((type (decorator-type decorator))))
          (let ((label (decorator-label decorator))))
          (let ((image (decorator-image decorator))))
          (let ((options (decorator-options decorator))))
          (let ((accelerator (decorator-accelerator decorator))))
          (let ((mnemonic (decorator-mnemonic decorator))))
          (let ((documentation (decorator-documentation decorator))))
          (let ((resource-id (decorator-resource-id decorator))))
          (dylan-select inherit-menu
            :|menu| =>
              (setf accelerator $unsupplied)
              (setf mnemonic $unsupplied)
            :|accelerators| =>
              (setf label nil)
            otherwise => nil)
          (apply add-command-table-menu-item
                command-table label type object
                :image image
                :accelerator accelerator :mnemonic mnemonic
                :documentation documentation :resource-id resource-id
                :error? nil options))))))

(defmethod remove-command-table
    ((command-table <standard-command-table>)) (declare (dylan-results))
  (funcall ; This could hack inheritance, too...
  remhash *command-tables* command-table))

; The global command table
; Things like the Mouse-Right (menu) translator live here.
(defparameter *global-command-table* (make <command-table>
           :name :|global-command-table|
           :inherit-from (vector)) (declare (dylan-type *global-command-table* <standard-command-table>)))

; CLIM's general "user" command table
(defparameter *user-command-table* (make <command-table>
           :name :|user-command-table|
           :inherit-from (vector *global-command-table*)) (declare (dylan-type *user-command-table* <standard-command-table>)))


;/ Inheritance

;--- This should be more careful to hit each command table only once
;--- (see the new version in CLIM for how to do this)
(defmethod do-command-table-inheritance
    ((function <function>) (command-table <standard-command-table>)
     &key (do-inherited? t)) (declare (dylan-results))
  (function command-table)
  (when do-inherited?
    (loop for comtab in command-table-inherit-from (command-table) do
      (do-command-table-inheritance function comtab :do-inherited? t))))

(defmethod command-present?
    ((command-table <standard-command-table>) (command <command-oid>))
 (declare (dylan-results present?))
  (gethash (command-table-commands command-table) command))

(defmethod command-accessible?
    ((command-table <standard-command-table>) (command <command-oid>))
 (declare (dylan-results (command-table (false-or <standard-command-table>))))
  (block return
    (do-command-table-inheritance
      (lambda (comtab)
         (when (command-present? comtab command)
           (return comtab)))
       command-table)
    nil))


;/ Adding and removing commands

(defmethod add-command
    ((command-table <standard-command-table>) (command <command-oid>)
     &key label name menu image
          (accelerator $unsupplied) (mnemonic $unsupplied) resource-id
          (error? t)) (declare (dylan-results))
  (let ((label (or label name))))                (funcall ; for compatibility
  check-type label (false-or <string>))
  (when (command-present? command-table command)
    (when error?
      (cerror "Remove the command and proceed"
             "The command %= is already present in %=" command command-table))
    (remove-command command-table command))
  (let ((menu-label nil)))
  (let ((menu-options (list))))
  (when menu
    (setf menu-label (cond ((instance? menu <list>) (head menu)) (t menu)))
    (setf menu-options (cond ((instance? menu <list>) (tail menu)) (t (list)))))
  (check-type menu-label (false-or <string>))
  (let ((commands (command-table-commands command-table))))
  (cond (label
    (add-command-line-name command-table command label))
  (t
    (setf (gethash commands command) t)))
  (dylan-case
    menu =>
      (let ((type (cond ((instance? command <function>) <function>) (t <command>)))))
      (apply add-command-table-menu-item
            command-table menu-label type command
            :image image
            :accelerator accelerator :mnemonic mnemonic :resource-id resource-id
            :error? error? menu-options)
    (or (and (supplied? accelerator) accelerator)
    (and (supplied? mnemonic) mnemonic)) =>
      (let ((type (cond ((instance? command <function>) <function>) (t <command>)))))
      (add-command-table-menu-item
        command-table nil type command
         :accelerator accelerator :mnemonic mnemonic :resource-id resource-id
         :error? error?)))

(defmethod add-command
    ((command-table <standard-command-table>) (decorator <command-decorator>)
     &key label name menu image
          (accelerator $unsupplied) (mnemonic $unsupplied) resource-id
          (error? t)) (declare (dylan-results))
  (ignore menu)
  (let ((object (decorator-object decorator))))
  (let ((type (decorator-type decorator))))
  (let ((label (or (or label name) (decorator-label decorator)))))
  (let ((image (or image (decorator-image decorator)))))
  (let ((accelerator (cond ((supplied? accelerator) accelerator) (t (decorator-accelerator decorator))))))
  (let ((mnemonic (cond ((supplied? mnemonic) mnemonic) (t (decorator-mnemonic decorator))))))
  (let ((resource-id (or resource-id (decorator-resource-id decorator)))))
  (add-command-table-menu-item
    command-table label type object
     :image image
     :accelerator accelerator :mnemonic mnemonic :resource-id resource-id
     :error? error?))


(defmethod remove-command
    ((command-table <standard-command-table>) (command <command-oid>)) (declare (dylan-results))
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
  // Remove old menu items
  (let ((menu (command-table-menu command-table))))
  (let ((decorators (list))))
  (when menu
    (loop for decorator :: <command-decorator> in menu do
      (when (and (or (eq (decorator-type decorator) <command>)
             (eq (decorator-type decorator) <function>))
            (equal (decorator-object decorator) command))
        (push! decorators decorator)))
    (loop for decorator in decorators do
      (remove! menu decorator)))
  (remhash (command-table-commands command-table) command))

(defmethod remove-command
    ((command-table <standard-command-table>) (decorator <command-decorator>)) (declare (dylan-results))
  (remove-command command-table (decorator-object decorator)))

#|
define method remove-command-entirely (command :: <command-oid>) => ()
  for (command-table in *command-tables*)
    remove-command(command-table, command)
  end
end method remove-command-entirely;
|#

(defmethod do-command-table-commands
    ((function <function>) (command-table <standard-command-table>)
     &key (do-inherited? nil)) (declare (dylan-results))
  (dynamic-extent function)
  (do-command-table-inheritance
    (lambda (comtab)
       (loop for command in key-sequence (command-table-commands (comtab)) do
         (function command comtab)))
     command-table
     :do-inherited? do-inherited?))


;/ Command table menus

; The radio box and check box types are a bit odd:
;  add-command-table-menu-item
;    (command-table, symbol, <radio-box>, #t,        ;or <check-box>
;     items: #[#["True", #t], #["False", #f]],
;     label-key: first, value-key: second,
;     callback: method (g) format-out("Value changed to %=", gadget-value(g)) end)
(defmethod add-command-table-menu-item
    ((command-table <standard-command-table>) label type object
     &rest keys
     &key documentation (after :|end|)
          (accelerator $unsupplied) (mnemonic $unsupplied) resource-id
          image text-style (error? t)
          items label-key value-key test callback update-callback)
 (declare (dylan-results (decorator <command-decorator>)))
  (dynamic-extent keys)
  (ignore items text-style label-key value-key test callback update-callback)
  (let ((type (or type
      (dylan-select object by instance?
          <function> =>                 ; menu-item "New"  = new-file
            <function>
          <command> =>                 ; menu-item "New"  = make(<command>, function: new-file)
            <command>
          <command-table> =>         ; menu-item "File" = *file-command-table*
            <command-table>
          (subclass <command>) => ; menu-item "New"  = <new-file-command>
            <command>
          <list> =>                 ; menu-item "New"  = (<file-command>, new?: #t)
            <command>)))))
  (dylan-select type
    <command> , <function> , <command-table> =>
      (check-type label (false-or <string>))
    <menu> , <separator> , <push-box> , <radio-box> , <check-box> =>
      (check-type label (false-or (type-union <string> <symbol>))))
  (when (and (supplied? accelerator) accelerator)
    (assert (instance? accelerator <accelerator>)
           "%= is not a character or keyboard gesture" accelerator))
  (when (and (supplied? mnemonic) mnemonic)
    (assert (instance? mnemonic <mnemonic>)
           "%= is not a character or keyboard gesture" mnemonic))
  (check-type documentation (false-or <string>))
  (let ((menu (command-table-menu command-table))))
  (let ((old-item (and label
      (find-element menu (lambda ((decorator <command-decorator>))
                           (label-equal? (decorator-label decorator) label)))))))
  (when old-item
    (when error?
      (cerror "Remove the menu item and proceed"
             "The menu item %= is already present in %=" label command-table))
    (remove-command-table-menu-item command-table label))
  (setf (%accelerators command-table) nil)                ; decache
  (with-keywords-removed (equal options keys) (vector :after :accelerator :mnemonic :error?)
    (let ((menu (command-table-menu command-table))))
    (let ((decorator (make <command-decorator>
                         :object object
                         :type type
                         :label label
                         :image image
                         :options options
                         :accelerator accelerator
                         :mnemonic mnemonic
                         :documentation documentation
                         :resource-id resource-id))))
    (dylan-select after
      :|start| =>
        (setf menu (insert-at! menu decorator :|start|))
      :|end| , nil =>
        (setf menu (insert-at! menu decorator :|end|))
      :|sort| =>
        (add! menu decorator)
        (local (local-method label-less? (x y) (declare (dylan-results (less? <boolean>)))
                (dylan-case
                  (not x) => t
                  (not y) => nil
                  otherwise => (string-less? x y))))
        (setf (command-table-menu command-table)
          (sort! menu
                   :test (lambda ((x <command-decorator>) (y <command-decorator>))
                           (label-less? (decorator-label x) (decorator-label y)))))
      otherwise =>
        (cond ((instance? after <string>)
          (let ((index (find-key menu
                       (lambda ((decorator <command-decorator>))
                         (label-equal? (decorator-label decorator) after))))))
          (cond (index
            (setf menu (insert-at! menu decorator index)))
          (t
            (error "There is no menu item named %= for 'after:'" after))))
        (t
          (error "The value for 'after:' is not a string, #\"start\", #\"end\", or #\"sort\""))))
    (setf (funcall ; Might have done something destructive above, so be careful
    command-table-menu command-table) menu)
    ; Now that the command is accessible via a menu (or accelerator),
    ; make sure that we've really imported it
    (when (or (eq type <command>) (eq type <function>))
      (let ((commands (command-table-commands command-table))))
      (let ((old-name (gethash commands object))))
      (setf (gethash commands object) (or old-name t)))
    decorator))

(defmethod remove-command-table-menu-item
    ((command-table <standard-command-table>) label) (declare (dylan-results))
  (check-type label (false-or (type-union <string> <symbol>)))
  (let ((menu (command-table-menu command-table))))
  (let ((index (find-key menu
                       (lambda ((decorator <command-decorator>))
                         (label-equal? (decorator-label decorator) label))))))
  (when index
    (setf ;--- Is it right for this to remove the whole item even
    ;--- if there is still a keystroke accelerator?
    menu (remove-at! menu index))
    (setf (%accelerators command-table) nil)        ; decache
  ))

(defmethod do-command-table-menu-items
    ((function <function>) (command-table <standard-command-table>)
     &key label name (do-inherited? nil)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((label (or label name))))                (funcall ; for compatibility
  do-command-table-inheritance
    (lambda (comtab)
       (loop for decorator :: <command-decorator> in command-table-menu (comtab) do
         (when (or (not label)
               (label-equal? (decorator-label decorator) label))
           (function decorator comtab))))
     command-table
     :do-inherited? do-inherited?))

; Starting from the given command table, calls 'function' on all
; of the commands in the command table's menu and all its sub-menus
(defmethod do-command-table-menu-commands
    ((function <function>) (command-table <standard-command-table>))
  (dynamic-extent function)
  (local (local-method do-one ((decorator <command-decorator>) comtab)
          (let ((object (decorator-object decorator))))
          (let ((type (decorator-type decorator))))
          (dylan-select type
            <function> => (function object comtab)
            <command> => (function object comtab)
            <command-table> => (do-command-table-menu-commands function object)
            otherwise => nil)))
  (do-command-table-menu-items do-one command-table))

; Menu labels can be #f, but we don't want that to match the string "#f"
(defun label-equal? (s1 s2) (declare (dylan-results (true? <boolean>)))
  (and (and s1 s2)
  (cond ((or (instance? s1 <symbol>) (instance? s2 <symbol>))
      (eq s1 s2))
    (t
      (string-equal? s1 s2)))))


;/ Command menu bars and tool bars

(defmethod make-command-menu-bar
    ((framem <frame-manager>) (frame <simple-frame>)
     &key (command-table (frame-command-table frame)))
 (declare (dylan-results (menu-bar (false-or <menu-bar>))))
  (when command-table
    (with-frame-manager framem
      (let ((menus (make-menus-from-command-table command-table frame framem))))
      (when menus
        (make <menu-bar> :children menus)))))

;---*** If the command table has a resource ID, do we skip all this?
(defmethod make-menus-from-command-table
    ((command-table <standard-command-table>)
     (frame (false-or <frame>)) (framem <frame-manager>)
     &key (label "Misc")) (declare (dylan-results (menus <sequence>)))
  (let ((misc-items (make <stretchy-vector>))) (declare (dylan-type misc-items <stretchy-object-vector>)))
  (let ((menus (make <stretchy-vector>))) (declare (dylan-type menus <stretchy-object-vector>)))
  (loop for decorator :: <command-decorator> in command-table-menu (command-table) do
    (let ((type (decorator-type decorator))))
    (dylan-select type
      <command-table> =>
        (let ((comtab (decorator-object decorator))))
        (let ((menu (make-menu-from-command-table-menu
                       (command-table-menu comtab) frame framem
                        :label (as <string> (decorator-label decorator))
                        :mnemonic (decorator-mnemonic decorator)
                        :documentation (decorator-documentation decorator)
                        :resource-id (decorator-resource-id decorator)
                        :command-table comtab
                        :use-accelerators? t))))
        (add! menus menu)
      <menu> =>
        ; Call the menu creation function to create the menu contents
        (let ((menu (make <menu>
                        :children (funcall (decorator-object decorator) frame)
                        :label (as <string> (decorator-label decorator))
                        :mnemonic (decorator-mnemonic decorator)
                        :documentation (decorator-documentation decorator)
                        :resource-id (decorator-resource-id decorator)))))
        (add! menus menu)
      otherwise =>
        (add! misc-items decorator)))
  (unless (empty? misc-items)
    (let ((misc-menu (make-menu-from-command-table-menu misc-items frame framem
                                                      :label label
                                                      :use-accelerators? t))))
    (add! menus misc-menu))
  menus)

(defmethod make-menu-from-command-table-menu
    ((decorators <sequence>)
     (frame (false-or <frame>)) (framem <frame-manager>)
     &key owner command-table label documentation resource-id
          (mnemonic $unsupplied) (item-callback $unsupplied)
          (use-accelerators? nil))
 (declare (dylan-results (menu <menu>)))
  (let ((menu-items (make <stretchy-vector>))) (declare (dylan-type menu-items <stretchy-object-vector>)))
  (with-frame-manager framem
    (local (local-method button-for-command
              ((decorator <command-decorator>)) (declare (dylan-results (button <menu-button>)))
            (let ((command (decorator-object decorator))))
            (multiple-value-bind (callback command) (callback-for-command command))
            (make <push-menu-button>
                 :command command
                 :label (as <string> (decorator-label decorator))
                 :value command
                 :accelerator (and use-accelerators? (decorator-accelerator decorator))
                 :mnemonic (decorator-mnemonic decorator)
                 :documentation (decorator-documentation decorator)
                 :resource-id (decorator-resource-id decorator)
                 :enabled? (or (not frame) (command-enabled? command frame))
                 :activate-callback
                   (cond ((supplied? item-callback) item-callback)
                   (t callback))))
          (local-method menu-for-command-table
              ((decorator <command-decorator>)) (declare (dylan-results (menu <menu>)))
            (let ((comtab (decorator-object decorator))))
            (make-menu-from-command-table-menu
              (command-table-menu comtab) frame framem
               :label (as <string> (decorator-label decorator))
               :mnemonic (decorator-mnemonic decorator)
               :documentation (decorator-documentation decorator)
               :resource-id (decorator-resource-id decorator)
               :command-table comtab
               :use-accelerators? use-accelerators?))
          ; Example:
          ;  add-command-table-menu-item
          ;    (command-table, symbol, <radio-box>, #f,
          ;     items: #[#["Direct methods", #f], #["All methods", #t]],
          ;     label-key: first, value-key: second,
          ;     callback: method (g) sheet-frame(g).all-methods? := gadget-value(g) end)
          (local-method component-for-box
              ((decorator <command-decorator>) selection-mode)
           (declare (dylan-results (menu-box <menu-box>)))
            (let ((options (decorator-options decorator))))
            (let ((items (get-property options :items :default (list)))))
            (let ((callback (get-property options :callback))))
            (let ((label-key (get-property options :label-key :default collection-gadget-default-label-key))))
            (let ((value-key (get-property options :value-key :default collection-gadget-default-value-key))))
            (let ((test (get-property options :test :default ==))))
            (let ((update-callback (get-property options :update-callback))))
            (let ((callback-args (cond ((eq selection-mode :|none|)
                  (vector :activate-callback callback))
                (t
                  (vector :value-changed-callback callback))))))
            (apply make <menu-box>
                  :command callback
                  :items items
                  :selection-mode selection-mode
                  :resource-id (decorator-resource-id decorator)
                  :value (decorator-object decorator)
                  :label-key label-key
                  :value-key value-key :test test
                  :update-callback update-callback
                  callback-args))
          (local-method collect-buttons
              ((buttons <stretchy-object-vector>)) (declare (dylan-results))
            (unless (empty? buttons)
              (add! menu-items
                   (make <push-menu-box>
                        :children (as <simple-vector> buttons)))
              (setf (size buttons) 0))))
    (let ((buttons (make <stretchy-vector>))) (declare (dylan-type buttons <stretchy-object-vector>)))
    (local (local-method do-decorators ((decorators <sequence>)) (declare (dylan-results))
            (loop for decorator :: <command-decorator> in decorators do
              (let ((type (decorator-type decorator))))
              (dylan-select type
                <function> , <command> =>
                  (add! buttons (button-for-command decorator))
                <command-table> =>
                  (add! buttons (menu-for-command-table decorator))
                <menu> =>
                  ; Call the menu creation function to create the menu contents
                  (let ((menu (make <menu>
                                  :children (funcall (decorator-object decorator) frame)
                                  :label (as <string> (decorator-label decorator))
                                  :mnemonic (decorator-mnemonic decorator)
                                  :documentation (decorator-documentation decorator)
                                  :resource-id (decorator-resource-id decorator)))))
                  (add! buttons menu)
                <separator> =>
                  (collect-buttons buttons)
                  ; If the separator specifies a command table, that means we
                  ; should "inline" it in the current menu right after the separator
                  (when (instance? (decorator-object decorator) <command-table>)
                    (do-decorators (command-table-menu (decorator-object decorator))))
                <radio-box> =>
                  (collect-buttons buttons)
                  (add! menu-items (component-for-box decorator :|single|))
                <check-box> =>
                  (collect-buttons buttons)
                  (add! menu-items (component-for-box decorator :|multiple|))
                <push-box> =>
                  (collect-buttons buttons)
                  (add! menu-items (component-for-box decorator :|none|))))))
    (do-decorators decorators)
    (make <menu>
         :owner owner
         :label label
         :command command-table
         :mnemonic mnemonic
         :documentation documentation
         :resource-id resource-id
         ; No need to group the last buttons...
         :children (concatenate menu-items buttons))))


(defmethod make-command-tool-bar
    ((framem <frame-manager>) (frame <simple-frame>)
     &key (command-table (frame-command-table frame)))
 (declare (dylan-results (tool-bar (false-or <tool-bar>))))
  (when command-table
    ; An alist of #[command-table buttons]
    ; We do this in order to flatten out any command table inheritance,
    ; since tool bars are not hierarchical
    (let ((comtab-buttons (make <stretchy-vector>))) (declare (dylan-type comtab-buttons <stretchy-object-vector>)))
    (with-frame-manager framem
      (local (local-method button-for-command
                ((decorator <command-decorator>)) (declare (dylan-results (button <button>)))
              (let ((command (decorator-object decorator))))
              (multiple-value-bind (callback command) (callback-for-command command))
              (make <push-button>
                   :command command
                   :value command
                   :label (decorator-image decorator)
                   :accelerator (decorator-accelerator decorator)
                   :mnemonic (decorator-mnemonic decorator)
                   ; The documentation is typically used as a "tool tip",
                   ; so we use the item's label instead of the item's
                   ; documentation since it looks so much better
                   :documentation (as <string> (decorator-label decorator))
                   :enabled? (or (not frame) (command-enabled? command frame))
                   :activate-callback callback))
            (local-method component-for-box
                ((decorator <command-decorator>) selection-mode)
             (declare (dylan-results (menu-box <menu-box>)))
              (let ((options (decorator-options decorator))))
              (let ((items (get-property options :items :default (list)))))
              (let ((callback (get-property options :callback))))
              (let ((label-key (get-property options :label-key
                               :default collection-gadget-default-label-key))))
              (let ((value-key (get-property options :value-key
                               :default collection-gadget-default-value-key))))
              (let ((test (get-property options :test :default ==))))
              (make <menu-box>
                   :command callback
                   :items items
                   :selection-mode selection-mode
                   :resource-id (decorator-resource-id decorator)
                   :value (decorator-object decorator)
                   :label-key label-key
                   :value-key value-key
                   :test test
                   :value-changed-callback callback))
            (local-method collect-buttons ((command-table <standard-command-table>)) (declare (dylan-results))
              (let ((entry (find-pair comtab-buttons command-table))))
              (unless entry                ; do each command table only once
                (let ((buttons (make <stretchy-vector>))))
                (add! comtab-buttons (vector command-table buttons))
                (loop for decorator :: <command-decorator> in command-table-menu (command-table) do
                  (let ((type (decorator-type decorator))))
                  (dylan-select type
                    <function> , <command> =>
                      (when (decorator-image decorator)
                        (add! buttons (button-for-command decorator)))
                    <command-table> =>
                      (collect-buttons (decorator-object decorator))
                    <menu> =>
                      (error "Menus not supported in command-table tool bars")
                    <separator> =>
                      (when (instance? (decorator-object decorator) <command-table>)
                        (collect-buttons (decorator-object decorator)))
                    <radio-box> =>
                      (when (decorator-image decorator)
                        (add! buttons (component-for-box decorator :|single|)))
                    <check-box> =>
                      (when (decorator-image decorator)
                        (add! buttons (component-for-box decorator :|multiple|)))
                    <push-box> =>
                      (when (decorator-image decorator)
                        (add! buttons (component-for-box decorator :|none|))))))))
      (collect-buttons command-table)
      ; Each command table gets its own closely spaced vbox
      (let ((boxes (make <stretchy-vector>))))
      (loop for entry in comtab-buttons do
        (let ((buttons (aref entry 1))))
        (unless (empty? buttons)
          (add! boxes (make <row-layout>
                           :children buttons
                                 :x-spacing 0))))
      (funcall ; Now make the tool bar with a little space between vboxes
      make <tool-bar>
           :child (make <row-layout>
                       :children boxes
                       :x-spacing 2)))))


(defmethod do-frame-commands
    ((function <function>) (frame <frame>)
     &key (test <function> identity)
          (menu-bar? t) (tool-bar? t) (owned-menus? t))
 (declare (dylan-results))
  (local (local-method maybe-do-sheet-command (sheet) (declare (dylan-results))
          (when (gadget? sheet)
            (let ((command (gadget-command sheet))))
            (cond ((and command (test command))
              (function sheet command))))))
  (when menu-bar?
    (let ((menu-bar (frame-menu-bar frame))))
    (when menu-bar
      (do-sheet-tree maybe-do-sheet-command menu-bar)))
  (when tool-bar?
    (let ((tool-bar (frame-tool-bar frame))))
    (when tool-bar
      (do-sheet-tree maybe-do-sheet-command tool-bar)))
  (when owned-menus?
    (loop for menu in frame-owned-menus (frame) do
      (do-sheet-tree maybe-do-sheet-command menu))))

; Map over all gadgets corresponding to a command.  Command might be a
; command, a command function, or even a command table.  Note that this
; won't find sub-menus that were added with a type of <menu>.
(defmethod do-command-menu-gadgets
    ((function <function>) (frame <frame>)
     (command (type-union <command> <function> <command-table>))
     &key (menu-bar? t) (tool-bar? t) (owned-menus? t))
 (declare (dylan-results))
  (do-frame-commands
    (lambda ((gadget <gadget>) gcommand)
       (cond ((or (equal gcommand command)
             (and (instance? gcommand <functional-command>)
                  (equal (command-function gcommand) command)))
         (function gadget)))) frame
     :menu-bar? menu-bar? :tool-bar? tool-bar? :owned-menus? owned-menus?))

(defmethod do-command-menu-gadgets
    ((function <function>) (frame <frame>)
     (command (subclass <command>))
     &key (menu-bar? t) (tool-bar? t) (owned-menus? t))
 (declare (dylan-results))
  (do-frame-commands
    (lambda ((gadget <gadget>) gcommand)
       (cond ((or (or (equal gcommand command)
             (and (instance? gcommand <class>)
                  (subtype? gcommand command)))
             (and (instance? gcommand <list>)
                  (subtype? (head gcommand) command)))
         (function gadget)))) frame
     :menu-bar? menu-bar? :tool-bar? tool-bar? :owned-menus? owned-menus?))


;/ Keystroke accelerators

(defmethod do-command-table-accelerators
    ((function <function>) (command-table <standard-command-table>)
     &key accelerator (do-inherited? nil)) (declare (dylan-results))
  (dynamic-extent function)
  (do-command-table-inheritance
    (lambda (comtab)
       (loop for decorator :: <command-decorator> in command-table-menu (comtab) do
         (when (and (decorator-accelerator decorator)
               (or (not accelerator)
                  (equal (decorator-accelerator decorator) accelerator)))
           (function decorator comtab))))
     command-table
     :do-inherited? do-inherited?))

(defmethod command-table-accelerators
    ((command-table <standard-command-table>))
 (declare (dylan-results (accelerators <vector>)))
  (or (%accelerators command-table)
  (progn
      (let ((accelerators (make <stretchy-vector>))) (declare (dylan-type accelerators <stretchy-object-vector>)))
      (loop for decorator :: <command-decorator> in command-table-menu (command-table) do
        (let ((accelerator (decorator-accelerator decorator))))
        (when (and (supplied? accelerator) accelerator)
          (add! accelerators accelerator)))
      (setf (%accelerators command-table) accelerators)
      accelerators)))


;/ Stubs for command line names

(defgeneric add-command-line-name
    ((command-table <command-table>) command command-name) (declare (dylan-modifiers open))) (=>)

(defgeneric remove-command-line-name
    ((command-table <command-table>) command-name) (declare (dylan-modifiers open))) (=>)

(defgeneric do-command-line-names
    ((function <function>) (command-table <command-table>) &key do-inherited?) (declare (dylan-modifiers open))) (=>)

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


/// Stubs for presentation translators

(defgeneric add-presentation-translator
    ((command-table <command-table>) translator &key error?) (declare (dylan-modifiers open))) (=>)

(defgeneric remove-presentation-translator
    ((command-table <command-table>) translator-name) (declare (dylan-modifiers open))) (=>)

(defgeneric do-presentation-translators
    ((function <function>) (command-table <command-table>) &key do-inherited?) (declare (dylan-modifiers open))) (=>)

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


/// Simple command-defining macrology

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
