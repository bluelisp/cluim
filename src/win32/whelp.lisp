;;; Module:    win32-duim
;;; Synopsis:  Win32 help implementation
;;; Author:    Jason Trenouth, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 Help management

; We could potentially have several FFI declarations for WinHelp
; One for each type of data (4th argument). This way the FFI would
; automatically take care of translating things like Dylan strings
; into Char*'s (addresses of C strings). However, the code in this
; file was already divided up to use a single call to WinHelp so I
; just added explicit conversions (eg calls 'pointer-address', etc)
; into the various 'help-data' methods. (Jason -- 26th March 1997)

;/ Help Systems

(defclass <win32-help-system> (<help-system>) () (declare (dylan-modifiers abstract)))

(defclass <winhelp> (<win32-help-system>) ((dylan-slot
  keyword :name = "WinHelp")) (declare (dylan-modifiers sealed)))

(defclass <htmlhelp> (<win32-help-system>) ((dylan-slot
  keyword :name = "HTMLHelp")) (declare (dylan-modifiers sealed)))

(setf ; Initialize the default help system on Windows
*default-help-system* (make <htmlhelp>))


;/ Windows help display

(defconstant <c-string-help-command> <help-run-macro>)
(defconstant <alink-help-command> <help-on-keyword>)

(define-macro with-help-data
  (dylan-brace (with-help-data ? (equal data:name ?) system:expression ? command:expression
      ? : body))
    => (dylan-brace (do-with-help-data ? system ? command (lambda (? data) ? body))))

(defmethod do-with-help-data
    ((system <win32-help-system>)
     (command <help-command>) (continuation <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (continuation (help-data system command)))

(defmethod do-with-help-data
    ((system <win32-help-system>)
     (command <c-string-help-command>) (continuation <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (with-c-string (equal data (help-data system command))
    (continuation (pointer-address data))))

(defmethod do-with-help-data
    ((system <win32-help-system>)
     (command <alink-help-command>) (continuation <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (with-c-string (equal data (help-data system command))
    (with-stack-structure alink :: <lphh-aklink>
      (init-alink alink data)
      (continuation (pointer-address alink)))))

(defmethod init-alink ((alink <lphh-aklink>) (data <c-string>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (setf (cbstruct-value alink) (safe-size-of <hh-aklink>))
  (setf (freserved alink) nil)
  (setf (pszkeywords-value alink) data)
  (setf (pszurl-value alink) (null-pointer <lpctstr>))
  (setf (pszmsgtext-value alink) (null-pointer <lpctstr>))
  (setf (pszmsgtitle-value alink) (null-pointer <lpctstr>))
  (setf (pszwindow-value alink) (null-pointer <lpctstr>))
  (setf (findexonfail-value alink) t))

(defmethod display-help
    ((framem <win32-frame-manager>) (frame <basic-frame>)
     (command <help-command>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (block
    (let ((system (frame-manager-help-system framem))))
    (check-help-system-installed system)
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      (with-help-data (equal data system) command
        (do-display-help system
                        (window-handle top-sheet)
                        (help-path system command)
                        (help-id system command)
                        data)))
  (dylan-exception condition :: <help-system-error>
    (notify-user (format-to-string "%s" condition) :owner frame))))


;/ Registry utilities

(defclass <registry-entry-lookup-error> (<simple-error>) ((dylan-slot
  keyword :format-string = "Registry entry lookup error \"%s\" with code: %d")))

(defmethod make
    ((class (subclass <registry-entry-lookup-error>)) &key name result)
 (declare (dylan-results (condition <registry-entry-lookup-error>)))
  (next-method class :format-arguments (vector name result)))

(define-macro with-open-registry-subkey
  (dylan-brace (with-open-registry-subkey ? (equal subkey:name ?) key:expression ? name:expression ? body:body))
    => (dylan-brace (do-with-open-registry-subkey ? key ? name (lambda (? subkey) ? body))))

(defmethod do-with-open-registry-subkey
    (key subkeyname (body <function>)) (declare (dylan-results &rest values))
  (multiple-value-bind (result subkey) (regopenkeyex key subkeyname 0
                   (%logior $key-enumerate-sub-keys $key-query-value)))
  (cond ((equal result $error-success)
    (block
      (body subkey)
    (dylan-cleanup
      (regclosekey subkey))))
  (t
    (error (make <registry-entry-lookup-error> :name subkeyname :result result)))))

(define-macro with-open-registry-path
  (dylan-brace (with-open-registry-path ? (equal subkey:name ?) key:expression ? path:* ? body:body))
    => (dylan-brace (do-with-open-registry-path ? key (list ? path) (lambda (? subkey) ? body))))

(defmethod do-with-open-registry-path
    (key path (body <function>)) (declare (dylan-results &rest values))
  (cond ((empty? path)
    (body key))
  (t
    (with-open-registry-subkey (equal subkey key) (first path)
      (do-with-open-registry-path subkey (tail path) body)))))

#|---*** No longer used ...
define method read-registry-string
    (key, name) => (value)
  let buffer-size :: <integer> = 2048;
  with-stack-structure (buffer :: <C-string>, size: buffer-size)
    with-stack-structure (count :: <LPDWORD>)
      pointer-value(count) := buffer-size;
      let (result, type)
        = RegQueryValueEx(key, name, null-pointer(<LPDWORD>), buffer, count);
      if (result ~= $ERROR-SUCCESS | type ~= $REG-SZ)
        error(make(<registry-entry-lookup-error>, name: name, result: result))
      else
        as(<byte-string>, buffer)
      end
    end
  end
end method read-registry-string;
|#


/// Installation checking

(defgeneric check-help-system-installed
    ((system (false-or <help-system>)))) (=>)

(defmethod check-help-system-installed
    ((system <help-system>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (help-system-installed? system)
    (error (make <help-system-not-installed> :system system))))

(defmethod check-help-system-installed
    ((system (eql nil))) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (error (make <no-help-system>)))


;/ See <http://msdn.microsoft.com/workshop/author/htmlhelp/faq.asp#17> which
;/ describes how to check for the presence of HTML Help.
(defconstant $hhctrl-ocx "{ADB880A6-D8FF-11CF-9377-00AA003B7A11}")

(defmethod help-system-installed?
    ((system <htmlhelp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (installed? <boolean>)))
  (block
    (with-open-registry-path (equal hh-key $hkey-classes-root) "CLSID" $hhctrl-ocx
      ; If the key exists, HTMLHelp is installed...
      t)
  (dylan-exception condition :: <registry-entry-lookup-error>
    nil)))


;/ Help display


;/ 'do-display-help' methods

(defmethod do-display-help
    ((system <winhelp>) handle path id data) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (winhelp handle path id data))

(defmethod do-display-help
    ((system <htmlhelp>) handle path id data) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (htmlhelp handle path id data))


;/ Help path

(defmethod help-path
    ((system <win32-help-system>) (command <help-command>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (path <string>)))
  "")

(defmethod help-path
    ((system <win32-help-system>) (command <help-from-source>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (path <string>)))
  (let ((path (as <string> (help-source-locator (help-source command))))))
  (cond ((path-has-window? path)
    path)
  (t
    (let ((window (help-path-window system command path))))
    (cond (window
      (concatenate path ">" window))
    (t
      path)))))

(defmethod path-has-window? ((path <string>)) (declare (dylan-results (window? <boolean>)))
  (member? #\> path))

;/ Help path window

(defmethod help-path-window
    ((system <win32-help-system>) (command <help-from-source>) (path <string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (window (false-or <string>))))
  (help-secondary-window command))

;/ Help ID (WinHelp)

(defmethod help-id
    ((system <winhelp>) (command <help-on-help>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-helponhelp)

(defmethod help-id
    ((system <winhelp>) (command <help-on-topics>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-finder)

(defmethod help-id
    ((system <winhelp>) (command <help-on-index>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-index)

(defmethod help-id
    ((system <winhelp>) (command <help-on-contents>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-contents)

(defmethod help-id
    ((system <winhelp>) (command <help-on-context>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  (cond ((help-popup? command)
    $help-contextpopup)
  (t
    $help-context)))

(defmethod help-id
    ((system <winhelp>) (command <help-on-keyword>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-key)

(defmethod help-id
    ((system <winhelp>) (command <help-run-macro>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-command)

(defmethod help-id
    ((system <winhelp>) (command <help-reposition>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-setwinpos)

(defmethod help-id
    ((system <winhelp>) (command <help-quit>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $help-quit)


;/ Help ID (HtmlHelp)

(defmethod help-id
    ((system <htmlhelp>) (command <help-on-index>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $hh-display-topic)

(defmethod help-id
    ((system <htmlhelp>) (command <help-on-contents>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $hh-display-topic)

(defmethod help-id
    ((system <htmlhelp>) (command <help-on-topics>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $hh-display-topic)

(defmethod help-id
    ((system <htmlhelp>) (command <help-on-context>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $hh-help-context)

(defmethod help-id
    ((system <htmlhelp>) (command <help-on-keyword>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  $hh-alink-lookup)


;/ Help data

(defmethod help-data
    ((system <win32-help-system>) (command <help-command>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (data <integer>)))
  0)

(defmethod help-data
    ((system <win32-help-system>) (command <help-on-context>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (data <integer>)))
  (help-topic-id command))

(defmethod help-data
    ((system <win32-help-system>) (command <help-on-keyword>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (data <string>)))
  (help-keyword command))

(defmethod help-data
    ((system <win32-help-system>) (command <help-run-macro>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (data <string>)))
  (help-macro command))

#|---*** This won't work yet!
define sealed method help-data
    (system :: <win32-help-system>, command :: <help-reposition>)
 => (data :: <integer>)
  let region = help-window-region(command);
  let (left, top, right, bottom) = box-edges(region);
  let info = make(<LPHELPWININFO>,
                  x:  left, y:  top,
                  dx: right - left, dy: bottom - top,
                  wMax: $SW-SHOWNA);
  info
end method help-data;
|#
