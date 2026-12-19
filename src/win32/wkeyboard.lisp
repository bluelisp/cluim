;;; Module:    win32-duim
;;; Synopsis:  Win32 keyboard mapping implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Keysym translations

(defconstant $vk->character-table (make <object-table>) (declare (dylan-type $vk->character-table <object-table>)))
(defconstant $vk->keysym-table (make <object-table>) (declare (dylan-type $vk->keysym-table <object-table>)))

(defun initialize-keysym-translations
    ((_port <win32-port>)) (declare (dylan-results))
  (let ((char-table $vk->character-table)) (declare (dylan-type char-table <object-table>)))
  (let ((sym-table $vk->keysym-table)) (declare (dylan-type sym-table <object-table>)))
  (let ((string (make <string> :size 1))))
  ; ASCII
  (loop for code :: <integer> from 32 to 126 do
    (let ((char (as <character> code))))
    (setf (aref string 0) (as-uppercase char))
    (setf (gethash char-table code) char)
    (setf (gethash sym-table code) (as <symbol> string)))
  ; Latin-1
  (loop for code :: <integer> from 160 to 255 do
    (let ((char (as <character> code))))
    (setf (aref string 0) (as-uppercase char))
    (setf (gethash char-table code) char)
    (setf (gethash sym-table code) (as <symbol> string)))
  (setf (funcall ; Miscellaneous standard characters
  gethash sym-table (as <integer> #\Space)) :|space|)
  (setf (gethash sym-table (as <integer> #\Tab)) :|tab|)
  (setf (gethash sym-table (as <integer> #\Backspace)) :|backspace|)
  (setf (gethash sym-table (as <integer> #\Newline)) :|newline|)
  (setf (gethash sym-table (as <integer> #\Return)) :|return|)
  (setf (gethash sym-table (as <integer> #\Page)) :|form|)
  (setf (gethash sym-table (as <integer> #\\e)) :|escape|)
  (setf (gethash sym-table (as <integer> #\Null)) :|null|)
  (setf (gethash sym-table 127) :|rubout|)
  ; Windows function keys
  (loop for entry :: <simple-object-vector> in
         vector (vector ($vk-cancel , :|cancel|) ,     ; or maybe #"abort"?
                vector ($vk-back , :|backspace|) ,
                vector ($vk-tab , :|tab|) ,
                vector ($vk-clear , :|clear|) ,      ; or maybe #"page"?
                vector ($vk-return , :|return|) ,
                ; vector($VK-LBUTTON,  #"lbutton"),
                ; vector($VK-MBUTTON,  #"mbutton"),
                ; vector($VK-RBUTTON,  #"rbutton"),
                vector ($vk-shift , :|shift|) ,
                vector ($vk-control , :|control|) ,
                vector ($vk-menu , :|meta|) ,
                vector ($vk-pause , :|pause|) ,
                vector ($vk-capital , :|capital|) ,    ; or maybe #"caps-lock"?
                vector ($vk-escape , :|escape|) ,
                ; vector($VK-SPACE,    #"space"),
                vector ($vk-prior , :|prior|) ,
                vector ($vk-next , :|next|) ,
                vector ($vk-end , :|end|) ,
                vector ($vk-home , :|home|) ,
                vector ($vk-left , :|left|) ,
                vector ($vk-up , :|up|) ,
                vector ($vk-right , :|right|) ,
                vector ($vk-down , :|down|) ,
                vector ($vk-select , :|select|) ,
                vector ($vk-print , :|print|) ,
                vector ($vk-execute , :|execute|) ,
                vector ($vk-snapshot , :|snapshot|) ,
                vector ($vk-insert , :|insert|) ,
                vector ($vk-delete , :|delete|) ,
                vector ($vk-help , :|help|) ,
                vector ($vk-lwin , :|lwin|) ,
                vector ($vk-rwin , :|rwin|) ,
                vector ($vk-apps , :|apps|) ,
                vector ($vk-numpad0 , :|numpad0|) ,
                vector ($vk-numpad1 , :|numpad1|) ,
                vector ($vk-numpad2 , :|numpad2|) ,
                vector ($vk-numpad3 , :|numpad3|) ,
                vector ($vk-numpad4 , :|numpad4|) ,
                vector ($vk-numpad5 , :|numpad5|) ,
                vector ($vk-numpad6 , :|numpad6|) ,
                vector ($vk-numpad7 , :|numpad7|) ,
                vector ($vk-numpad8 , :|numpad8|) ,
                vector ($vk-numpad9 , :|numpad9|) ,
                vector ($vk-add , :|add|) ,
                vector ($vk-subtract , :|subtract|) ,
                vector ($vk-multiply , :|multiply|) ,
                vector ($vk-divide , :|divide|) ,
                vector ($vk-separator , :|separator|) ,
                vector ($vk-decimal , :|decimal|) ,
                vector ($vk-f1 , :|f1|) ,
                vector ($vk-f2 , :|f2|) ,
                vector ($vk-f3 , :|f3|) ,
                vector ($vk-f4 , :|f4|) ,
                vector ($vk-f5 , :|f5|) ,
                vector ($vk-f6 , :|f6|) ,
                vector ($vk-f7 , :|f7|) ,
                vector ($vk-f8 , :|f8|) ,
                vector ($vk-f9 , :|f9|) ,
                vector ($vk-f10 , :|f10|) ,
                vector ($vk-f11 , :|f11|) ,
                vector ($vk-f12 , :|f12|) ,
                vector ($vk-f13 , :|f13|) ,
                vector ($vk-f14 , :|f14|) ,
                vector ($vk-f15 , :|f15|) ,
                vector ($vk-f16 , :|f16|) ,
                vector ($vk-f17 , :|f17|) ,
                vector ($vk-f18 , :|f18|) ,
                vector ($vk-f19 , :|f19|) ,
                vector ($vk-f20 , :|f20|) ,
                vector ($vk-f21 , :|f21|) ,
                vector ($vk-f22 , :|f22|) ,
                vector ($vk-f23 , :|f23|) ,
                vector ($vk-f24 , :|f24|) ,
                vector ($vk-numlock , :|numlock|) ,
                vector ($vk-scroll , :|scroll|)) do
    (let ((vk (aref entry 0))))
    (let ((keysym (aref entry 1))))
    (setf (gethash sym-table (logior vk $function-key-mask)) keysym)))


(defun virtual-key->keysym
    ((vk <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (key (false-or <symbol>))))
  (gethash $vk->keysym-table vk))

(defun keysym->virtual-key
    ((keysym <symbol>)) (declare (dylan-results (vk (false-or <integer>))))
  (block return
    (loop for ks keyed-by vk in $vk->keysym-table do
      (when (eq ks keysym)
        (return vk)))
    nil))


; If the virtual key code represents a key which has a corresponding
; to an ASCII character, then return that character
(defun virtual-key->character
    ((vk <integer>)) (declare (dylan-results (char (false-or <character>))))
  (dylan-case
    (equal vk $vk-space) => #\Space
    (and (>= ; Keysyms for other printable characters are handled differently...
    vk #x30) (<= vk #x5A)) => (as <character> vk)     ; '0'..'9', 'A'..'Z'
    otherwise => nil))

(defun character->virtual-key
    ((char <character>)) (declare (dylan-results (vk (false-or <integer>))))
  (dylan-case
    (eq char #\Space) => $vk-space
    (alphanumeric-char? char) => (as <integer> (as-uppercase char))
    otherwise => nil))


;/ Key translations

(defconstant $key-translations (make <array> :dimensions (vector #x100 3)) (declare (dylan-type $key-translations <array>)))

(defconstant $function-key-mask (ash 1 16) (declare (dylan-type $function-key-mask <integer>)))

(defmethod read-key-translations
    ((_port <win32-port>)) (declare (dylan-results))
  (let ((windows-nt? (eq (%os-name _port) :|Windows-NT|))) (declare (dylan-type windows-nt? <boolean>)))
  (let ((translations $key-translations)) (declare (dylan-type translations <array>)))
  ; 'transkey-buffer' is 2 long because 'ToAscii' might return two chars
  ; when the layout indicates a dead key (accent or diacritic) and it can't
  ; be composed to form a single character
  (with-stack-structure ascii-buffer :: <ptchar> :element-count 2
    (with-stack-structure unicode-buffer :: <pwchar> :element-count 2
      (with-stack-structure keystate-buffer :: <lpbyte> :element-count #x100
        (loop for i :: <integer> from 0 below #x100 do
          (setf (pointer-value keystate-buffer :index i) 0))
        ; column 0 -- unmodified
        ; column 1 -- Shift
        ; column 2 -- AltGr (might be gotten via Ctrl+Alt)
        (loop for state :: <integer> from 0 below 3 do
          (dylan-select state
            0 =>
              nil
            1 =>
              (setf (pointer-value keystate-buffer :index $vk-shift) #x80)
            2 =>
              (setf (pointer-value keystate-buffer :index $vk-shift) #x00)
              (setf (pointer-value keystate-buffer :index $vk-control) #x80)
              (setf (pointer-value keystate-buffer :index $vk-menu) #x80))
          (loop for vk :: <integer> from 0 below #x100 do
            ; First call to 'toUnicode'/'toAscii' is to flush the dead-key buffer
            (cond (windows-nt?
              (tounicode 32 0 keystate-buffer unicode-buffer 2 0)
              (let ((result (tounicode vk 0 keystate-buffer unicode-buffer 2 0))))
              (setf (aref translations vk state)
                (cond ((equal result 1)
                     (as <integer> (pointer-value unicode-buffer :index 0)))
                   (t
                     (logior $function-key-mask vk)))))
            (t
              (toascii 32 0 keystate-buffer ascii-buffer 0)
              (let ((result (toascii vk 0 keystate-buffer ascii-buffer 0))))
              (setf (aref translations vk state)
                (cond ((equal result 1)
                     (as <integer> (pointer-value ascii-buffer :index 0)))
                   (t
                     (logior $function-key-mask vk))))))))))))


;/ Keyboard event handling

; For detection of AltGr on Windows-95/98
(defconstant $extended-key-down (ash 1 24) (declare (dylan-type $extended-key-down <integer>)))

(defmethod handle-key-down
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  ; When fExtended is on, we might have AltGr
  (when (and (eq wparam $vk-menu)
        (not (zero? (%logand lparam $extended-key-down))))
    (setf (%extended-key-state _port) t))
  (let ((modifiers (update-modifier-state _port
                            :alt-key-is-meta? (and frame (frame-alt-key-is-meta? frame))
                            :allow-control-alt? (and frame (frame-allow-control-alt? frame))))) (declare (dylan-type modifiers <integer>)))
  (cond ((eq wparam $vk-cancel)
    (when (and (and (and _port frame)
          (equal (port-modifier-state _port) $control-key))
          (frame-keyboard-interrupt? frame))
      (signal (make <keyboard-interrupt>))))
  (t
    (let ((shift? (not (zero? (logand modifiers $shift-key))))))
    (let ((control? (not (zero? (logand modifiers $control-key))))))
    (let ((alt? (and (not (zero? (logand modifiers $alt-key))) (frame-alt-key-is-meta? frame)))))
    (let ((altgr? (not (zero? (logand modifiers $altgr-key))))))
    (let ((column (cond (altgr? 2) (shift? 1) (t 0)))) (declare (dylan-type column <integer>)))
    (let ((vk (aref $key-translations wparam column))) (declare (dylan-type vk <integer>)))
    (let ((no-char? (not (zero? (logand vk $function-key-mask))))))
    ; If shift is pressed and we're in column 1 (the usual case for shift)
    ; then discard the shift modifier unless columns 0 and 1 are the same.
    ; This allows us to pick up, e.g., shift-Enter, but stops ! getting processed
    ; as shift-!.  In the case of column 2 (AltGr), we keep the shift modifier.
    (when (and (and shift?
          (equal column 1))
          (or (not (equal vk (aref $key-translations wparam 0)))
             (equal vk $vk-space)))
      ; We also keep the shift modifier for capital letters when there are any
      ; bucky bits set, e.g., control-shift-C
      (unless (and (and (>= vk (as <integer> #\A)) (<= vk (as <integer> #\Z)))
              (or control? alt?))
        (setf modifiers (logand modifiers (lognot $shift-key)))))
    (local (local-method expect-wm-char? ()
            (cond ((and control? alt?)
              (funcall ; This is a special case -- we're processing this as Ctrl+Alt,
              ; but the may be a mapping for AltGr on this key, in which case
              ; a WM_CHAR _is_ expected
              zero? (logand (aref $key-translations wparam 2) $function-key-mask)))
            (t
              ; Normal case -- expect a WM_CHAR message unless there's no-char
              ; is true (this key doesn't correspond to a character) or Alt is
              ; true (this will generate a WM_SYSCHAR which we'll ignore)
              (not (or no-char? alt?)))))
          (local-method vk-is-keypad-digit? ()
            (let ((vk wparam)) (declare (dylan-type vk <integer>)))
            (let ((extended? (not (zero? (%logand lparam #x01000000))))))
            (or (and (>= vk $vk-numpad0) (<= vk $vk-numpad9))
            (and (not extended?)
               (or (or (and (>= vk $vk-prior) (<= vk $vk-down))
                  (equal vk $vk-insert))
                  (equal vk $vk-clear))))))
    ; If 'no-char?' is true, then this key is a key such as cursor left that
    ; doesn't correspond to a character, so we'd better handle it in the
    ; WM_KEYDOWN message.  If Alt is down, we handle it here to save having to
    ; worry about WM_SYSCHAR message.  If control is down, we handle it here,
    ; to prevent windows translating Ctrl-A to character 1, etc.
    ; If this is Shift-AltGr, we handle it here, since windows doesn't generate
    ; anything for this combination.
    (cond ((or (or (or no-char? control?) alt?) (and altgr? shift?))
      ; We're going to process the key here, so if we're expecting
      ; a WM_CHAR event, set the flag to ignore it
      (when (expect-wm-char?)
        (setf (%wm-char-state _port) nil))
      ; Don't handle this if it's Alt + a keypad number, since this
      ; is used to enter keys by character code
      (unless (and alt? (vk-is-keypad-digit?))
        (handle-key sheet <key-press-event> vk modifiers)))
    (t
      (setf (%wm-char-state ; In this case we are going to get a WM_CHAR.  Store the modifers
      ; for use when processing it
      _port) modifiers)))))
  t)

; Sometimes we get a WM_KEYUP rather than WM_SYSKEYUP on releasing an extended key
(defmethod handle-key-up
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  (when (and (frame-alt-key-is-meta? frame)
        (not (zero? (%logand lparam $extended-key-down))))
    (setf (%extended-key-state _port) nil))
  (let ((modifiers (update-modifier-state _port
                            :alt-key-is-meta? (and frame (frame-alt-key-is-meta? frame))
                            :allow-control-alt? (and frame (frame-allow-control-alt? frame))))) (declare (dylan-type modifiers <integer>)))
  (let ((shift? (not (zero? (logand modifiers $shift-key))))))
  (let ((altgr? (not (zero? (logand modifiers $altgr-key))))))
  (let ((column (cond (altgr? 2) (shift? 1) (t 0)))) (declare (dylan-type column <integer>)))
  (let ((vk (aref $key-translations wparam column))) (declare (dylan-type vk <integer>)))
  (handle-key sheet <key-release-event> vk modifiers)
  t)

(defmethod handle-char
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  (let ((flag (%wm-char-state _port))))
  (let ((modifiers (update-modifier-state _port
                            :alt-key-is-meta? (and frame (frame-alt-key-is-meta? frame))
                            :allow-control-alt? (and frame (frame-allow-control-alt? frame))))) (declare (dylan-type modifiers <integer>)))
  (cond ((eq (%os-name _port) :|Windows-NT|)
    ; Easy case -- wParam is Unicode
    (when flag
      (let ((char (as <character> wparam))))
      (handle-key sheet <key-press-event> nil modifiers :character char))
    (setf (%wm-char-state _port) 0))
  (t
    ; Input is encoded in the ANSI code page in Windows 95
    (cond (flag
      (cond ((and (and (> flag 0) (< flag 256)) (isdbcsleadbyte flag))
        ; Previous byte was lead byte, now we have a DBC
        (let ((external-code (+ (ash flag 8) wparam))))
        (let ((char (find-external-character external-code))))
        (when char
          (handle-key sheet <key-press-event> nil modifiers :character char))
        (setf (%wm-char-state _port) 0))
      (t
        ; Previous byte was not a lead byte.  This byte may or may not be.
        (cond ((and (and (> wparam 0) (< wparam 256)) (isdbcsleadbyte wparam))
          (setf (%wm-char-state ; Store this lead byte for next time around
          _port) wparam))
        (t
          ; Otherwise wParam contains whole character
          (let ((char (find-external-character wparam))))
          (when char
            (handle-key sheet <key-press-event> nil modifiers :character char))
          (setf (%wm-char-state _port) 0))))))
    (t
      (setf (%wm-char-state _port) 0)))))
  t)

; This gets used only on Windows-95/98
(defun find-external-character
    ((code <integer>)) (declare (dylan-results (character (false-or <character>))))
  ;---*** let charset = ef/ef-coded-character-set(w/*multibyte-code-page-ef*);
  ;---*** let char    = ef/find-external-char(code, char-set);
  (when (and (>= code 0) (<= code 255))
    (as <character> code)))

(defmethod handle-key
    ((sheet <sheet>) (class (subclass <keyboard-event>))
     (vk (false-or <integer>)) (modifiers <integer>)
     &key (character (false-or <character>) nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  (let ((focus (sheet-input-focus (or (port-input-focus _port) sheet)))))
  (when (sheet-handles-keyboard? focus)
    (let ((character (or character (gethash $vk->character-table vk)))))
    (let ((keysym (cond ((and vk (gethash $vk->keysym-table vk)) (gethash $vk->keysym-table vk))
        (character (standard-char->keysym character))
        (t nil)))))
    (let ((modifiers (cond ((and (and character (digit-char? character)) (zero? (logand modifiers $bucky-keys)))
          (logand modifiers (lognot $shift-key)))
        (t
          modifiers)))))
    (when (or character keysym)
      (distribute-event _port
                       (make class
                            :sheet focus
                            :modifier-state modifiers
                            :key-name keysym
                            :character character)))))


(defmethod handle-syskey-down
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  (cond ((frame-alt-key-is-meta? frame)
    (let ((alt? (eq wparam $vk-menu))))
    (setf (%alt-key-state _port) (not alt?))
    (handle-key-down sheet wparam lparam)
    ; Pass WM_SYSKEYDOWN messages through for Alt only
    (cond ((and alt? (not (eq (frame-alt-key-is-meta? frame) :|ignore-as-syskey|))) nil) (t t)))
  (t
    nil)))

(defmethod handle-syskey-up
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (port sheet))))
  (cond ((frame-alt-key-is-meta? frame)
    (let ((_port (port sheet))))
    (let ((alt? (eq wparam $vk-menu))))
    (dylan-case
      (not alt?) =>
        (funcall ; If it's not the Alt key, don't pass it through to Windows
        handle-key-up sheet wparam lparam)
        t
      (%alt-key-state _port) =>
        (funcall ; Another key was pressed after Alt.  In this case, we translate
        ; the WM_SYSKEYUP to a WM_KEYUP so that the menu isn't entered.
        defwindowproc (window-handle sheet) $wm-keyup wparam lparam)
        t
      otherwise =>
        ; Only in the case of pressing and releasing Alt do we pass this
        ; through to Windows.  Even then,  not if user has specified they
        ; don't want the standard Windows behavior.
        (let ((modifiers (update-modifier-state _port
                                  :alt-key-is-meta? (and frame (frame-alt-key-is-meta? frame))
                                  :allow-control-alt? (and frame (frame-allow-control-alt? frame))))) (declare (dylan-type modifiers <integer>)))
        (funcall ;---*** The VK surely isn't wParam, is it?
        handle-key sheet <key-release-event> wparam modifiers)
        (eq (frame-alt-key-is-meta? frame) :|ignore-as-syskey|)))
  (t
    nil)))

(defmethod handle-syschar
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore wparam lparam)
  (let ((frame (sheet-frame sheet))))
  (frame-alt-key-is-meta? frame))


;/ Modifier state handling

(defconstant $vk->modifier (vector (vector $vk-shift $shift-key nil)
           (vector $vk-control $control-key nil)
           (vector $vk-capital $capslock-key t)
           (vector $vk-menu $alt-key nil)) (declare (dylan-type $vk->modifier <simple-object-vector>)))

(defconstant $control+alt-key (logior $control-key $alt-key) (declare (dylan-type $control+alt-key <integer>)))

(defmethod update-modifier-state
    ((_port <win32-port>) &key (alt-key-is-meta? t) (allow-control-alt? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (state <integer>)))
  (let ((modifiers 0)) (declare (dylan-type modifiers <integer>)))
  (loop for entry :: <simple-object-vector> in $vk->modifier do
    (let ((vk (aref entry 0))) (declare (dylan-type vk <integer>)))
    (let ((mk (aref entry 1))) (declare (dylan-type mk <integer>)))
    (let ((toggle? (aref entry 2))))
    (when (get-key-state vk :toggle? toggle?)
      (setf modifiers (logior modifiers mk))))
  ; If control and alt are pressed on a keyboard which has an AltGr key,
  ; we can try to destinguish Ctrl+Alt from AltGr.  Make this distinction
  ; if 'alt-key-is-meta?' and 'allow-control-alt?' are both true, otherwise
  ; any Ctrl+Alt will act like AltGr.
  (when (and (and (%altgr-key? _port)
        (equal (logand modifiers $control+alt-key) $control+alt-key))
        (or (not (and alt-key-is-meta? allow-control-alt?))
           (get-altgr-state _port)))
    (setf modifiers (logior (logand modifiers (lognot $control+alt-key)) $altgr-key)))
  (setf (port-modifier-state _port) modifiers)
  modifiers)

; When the keyboard has an AltGr key rather than a right hand Alt key, this
; key generates RMENU and LCONTROL.  Unfortunately, these L vs. R VK's are not
; recognized on Windows-95/98 -- see the entry for GetAsynchKeyState.  In Win95/98,
; the WM_KEYDOWN message for AltGr has VK_MENU and fExtended attribute 1; hopefully
; that will enable detection of AltGr on that OS.
(defun get-altgr-state
    ((_port <win32-port>)) (declare (dylan-results (altgr? <boolean>)))
  (cond ((eq (%os-name _port) :|Windows-NT|)
    (and (get-key-state $vk-rmenu) (get-key-state $vk-lcontrol)))
  (t
    (and (and (%extended-key-state _port)
    (get-key-state $vk-menu)) (get-key-state $vk-control)))))

(defun get-key-state
    ((vk <integer>) &key (toggle? <boolean> nil)) (declare (dylan-modifiers inline))
 (declare (dylan-results (pressed? <boolean>)))
  (not (zero? (logand (getkeystate vk) (cond (toggle? #x0001) (t #x8000))))))


;/ Keyboard interrupt handling

(defmethod maybe-handle-keyboard-interrupt
    ((sheet <sheet>) (message <message-type>) (wparam <wparam-type>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (and (eq message $wm-keydown) (eq wparam $vk-cancel))
    (let ((_port (port sheet))))
    (let ((frame (sheet-frame sheet))))
    (when (and (and (and _port frame)
          (equal (port-modifier-state _port) $control-key))
          (frame-keyboard-interrupt? frame))
      (signal (make <keyboard-interrupt>)))))
