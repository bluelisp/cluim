;;; Module:    win32-duim
;;; Synopsis:  Win32 dialog implementation
;;; Author:    Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

;---*** These should be computed
; See WIG, pg. 388
(defconstant $dialog-border-base-units 3 (declare (dylan-type $dialog-border-base-units <integer>)))

(defconstant $exit-button-min-width 75 (declare (dylan-type $exit-button-min-width <integer>)))


;/ DUIM dialogs

(defclass <dialog-mirror> (<top-level-mirror>) ((dylan-slot
  sealed constant slot %owner :: false-or (<frame>) ,
    :required-init-keyword :owner)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dialog-mirror>))
(define-domain initialize sealed <dialog-mirror>)

(defmethod frame-window-styles
    ((frame <dialog-frame>))
 (declare (dylan-results (style <unsigned-int>) (extended-style <unsigned-int>)))
  ;---*** For some reason making a dialog with no title doesn't work,
  ;---*** but then screws up the layout calculations. So until it works
  ;---*** we'll just always supply a title.
  (let ((title? t)))      ;--- was 'frame-title(frame)';
  (let ((style (%logior $ws-overlapped
              (cond ((frame-minimize-box? frame) (%logior $ws-sysmenu $ws-minimizebox)) (t 0))
              (cond ((frame-maximize-box? frame) (%logior $ws-sysmenu $ws-maximizebox)) (t 0))
              (cond (title? $ws-caption) (t 0))
              (cond ((frame-resizable? frame) $ws-sizebox) (t 0))))))
  (let ((extended-style (%logior $ws-ex-dlgmodalframe
              (cond ((frame-always-on-top? frame) $ws-ex-topmost) (t 0))))))
  (values style extended-style))

(defmethod make-top-level-window
    ((frame <dialog-frame>) (sheet <win32-top-level-sheet>)
     (resource-id (eql nil))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (make-dialog-top-level-window frame sheet))

; Disambiguating method
(defmethod make-top-level-window
    ((frame <dialog-frame>) (sheet <win32-embedded-top-level-sheet>)
     (resource-id (eql nil))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (make-dialog-top-level-window frame sheet))

(defmethod make-dialog-top-level-window
    ((frame <dialog-frame>) (sheet <win32-top-level-sheet-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (let ((title (frame-title frame))))
  (let ((x (aref (frame-geometry frame) 0))))
  (let ((y (aref (frame-geometry frame) 1))))
  (let ((owner (frame-owner frame))))
  (let ((owner-top-level (and owner (top-level-sheet owner)))))
  (let ((owner-handle (cond ((and owner-top-level (sheet-mapped? owner-top-level))
        (window-handle owner-top-level))
      (t
        $null-hwnd)))))
  (multiple-value-bind (style extended-style) (frame-window-styles frame))
  ;--- Call compute-default-foreground/background/text-style to
  ;--- figure out what characteristics the mirror should have
  (let ((handle (createwindowex
        extended-style
         $dialog-class-name            (or ; See RegisterClass call
         title "")                    ; Text for window title bar
         style
         (or x $cw-usedefault)            (or ; x position
         y $cw-usedefault)            (- ; y position
         right left)                  (- ; width
         bottom top)                  ; height
         owner-handle                  ; dialog's owner
         $null-hmenu                   (funcall ; Use the window class menu
         application-instance-handle)
         $null-void))) (declare (dylan-type handle <hwnd>)))                   (funcall ; No data in our WM_CREATE
  check-result "CreateWindow (dialog)" handle)
  (values handle nil <dialog-mirror> (vector :owner owner)))

(defmethod update-dialog-resource-ids
    ((dialog <dialog-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
#|---*** Should be handled more directly now
  let exit-button = dialog-exit-button(dialog);
  exit-button & (gadget->id(exit-button) := $IDOK);
  let cancel-button = dialog-cancel-button(dialog);
  cancel-button & (gadget->id(cancel-button) := $IDCANCEL);
|#
  (let ((help-button (dialog-help-button dialog))))
  (and help-button (setf (gadget->id help-button) $idhelp)))

(defmethod cancel-frame
    ((dialog <dialog-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((button (dialog-cancel-button dialog))))
  (when (and button (gadget-enabled? button))
    (handle-gadget-activation button)))

(defmethod map-mirror
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ensure-dialog-position (sheet-frame sheet) mirror)
  (next-method)
  (let ((dialog (sheet-frame sheet))))
  (let ((owner (frame-owner dialog))))
  (update-dialog-resource-ids dialog)
  (and owner (register-dialog-mirror owner mirror)))

(defmethod unmap-mirror
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((dialog (sheet-frame sheet))))
  (let ((owner (frame-owner dialog))))
  (and owner (unregister-dialog-mirror owner mirror)))

;---*** We should try and ensure that dialogs are never bigger than
;---*** a standard Windows dialog should be.  Find the reference in
;---*** WIG (or wherever) that describes this.
(defmethod ensure-dialog-position
    ((frame <dialog-frame>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (multiple-value-bind (x y) (compute-dialog-position frame))
  (duim-debug-message "Setting position for %= to %d x %d" frame x y)
  (check-result "SetWindowPos"
               (setwindowpos handle $null-hwnd x y 0 0
                            (%logior $swp-noactivate $swp-nozorder
                                    $swp-nosize))))

(defmethod compute-dialog-position
    ((frame <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  ;--- Is there a better way to get this?  'frame-position' always
  ;--- gets the info from the top level sheet which isn't what
  ;--- we want here.
  (let ((sheet (top-level-sheet frame))))
  (multiple-value-bind (width height) (sheet-size sheet))
  (let ((geometry (frame-geometry frame))))
  (let ((frame-x (aref geometry 0))))
  (let ((frame-y (aref geometry 1))))
  (let ((frame-width (aref geometry 2))))
  (let ((frame-height (aref geometry 3))))
  (let ((width (or frame-width width))))
  (let ((height (or frame-height height))))
  (cond ((and frame-x frame-y)
    (values frame-x frame-y))
  (t
    (let ((_display (display sheet))))
    (let ((owner (frame-owner frame))))
    (let ((owner-top-sheet (and owner (top-level-sheet owner)))))
    (let ((owner-mirror (and owner-top-sheet (sheet-direct-mirror owner-top-sheet)))))
    (multiple-value-bind (screen-width screen-height) (sheet-size _display))
    (cond (owner-mirror
      ; Center the dialog over the client area
      (multiple-value-bind (owner-x owner-y) (client-to-screen-position owner-mirror 0 0))
      (let ((owner-handle (window-handle owner-mirror))))
      (multiple-value-bind (owner-width owner-height) (get-client-size owner-handle))
      (multiple-value-bind (x-offset y-offset) (frame-client-area-offset owner))
      (duim-debug-message "  Owner currently %d x %d, at %d, %d [offset %d x %d]"
                         owner-width owner-height owner-x owner-y
                         x-offset y-offset)
      (duim-debug-message "  Dialog currently %d x %d"
                         width height)
      (let ((x (max (min (- screen-width width)
                  (+ owner-x (floor/ (- owner-width width) 2)))
              0))))
      (let ((y (max (min (- screen-height height)
                  (+ owner-y (max (floor/ (- owner-height height) 2)
                                (- ;---*** andrewa: why do I need this 20?
                                y-offset 20))))
              0))))
      (values x y))
    (t
      (funcall ; Center the dialog on the screen
      values (max (floor/ (- screen-width width) 2) 0)
             (max (floor/ (- screen-height height) 2) 0)))))))


;/ Piggy-back on the default dialogs from gadget-panes for now

(defmethod frame-wrapper
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)
     (layout (false-or <sheet>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (sheet (false-or <sheet>))))
  (default-dialog-frame-wrapper framem dialog layout))

(defmethod update-frame-layout
    ((framem <win32-frame-manager>) (frame <dialog-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (update-default-dialog-layout framem frame))

(defmethod make-exit-button
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)
     (callback (false-or <callback-type>)) (label <string>)
     &rest initargs
     &key (enabled? (not (equal callback nil))) &allow-other-keys)
 (declare (dylan-results (button (false-or <push-button>))))
  (when callback
    (with-frame-manager framem
      (apply make <push-button>
            :activate-callback (lambda (button)
                                 (let ((dialog (sheet-frame button))))
                                 (execute-callback dialog callback dialog))
            :label label
            :enabled? enabled?
            :fixed-width? t
            :width $exit-button-min-width
            initargs))))

(defmethod default-dialog-border
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  (win32-dialog-x-pixels framem $dialog-border-base-units))

(defmethod default-dialog-spacing
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  (win32-dialog-y-pixels framem 4))

(defmethod default-dialog-button-spacing
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  (dylan-select dialog-exit-buttons-position (dialog)
    :|left| , :|right| => (win32-dialog-y-pixels framem 3)
    :|top| , :|bottom| => (win32-dialog-x-pixels framem 3)
    otherwise => (win32-dialog-x-pixels framem 3)))

(defmethod default-dialog-extra-size
    ((framem <win32-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (ignore framem)
  (window-frame-extra-size dialog))


;/ Dialog flow control

; Generate an ordinary exit event
(defmethod do-exit-dialog
    ((framem <win32-frame-manager>) (dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; On Windows, we need to re-enable the owner before we dismiss
  ; the dialog so that the focus gets returned to the right place
  (let ((owner (frame-owner dialog))))
  (let ((modal? (eq (frame-mode dialog) :|modal|))))
  (when (and owner modal?)
    (setf (frame-enabled? owner) t))
  (setf (frame-mapped? dialog) nil)
  (distribute-event (port dialog)
                   (make <dialog-exit-event>
                        :frame dialog
                        :destroy-frame? destroy?)))

; Generate an "error" exit event
(defmethod do-cancel-dialog
    ((framem <win32-frame-manager>) (dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((owner (frame-owner dialog))))
  (let ((modal? (eq (frame-mode dialog) :|modal|))))
  (when (and owner modal?)
    (setf (frame-enabled? owner) t))
  (setf (frame-mapped? dialog) nil)
  (distribute-event (port dialog)
                   (make <dialog-cancel-event>
                        :frame dialog
                        :destroy-frame? destroy?)))


;/ Utilities for the built-in dialogs

(defmethod dialog-owner-handle
    ((owner <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handle <hwnd>)))
  (window-handle owner))

(defmethod dialog-owner-handle
    ((owner <display>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handle <hwnd>)))
  $null-hwnd)


;/ Notify user

(defmethod do-notify-user
    ((framem <win32-frame-manager>) (owner <sheet>)
     (message <string>) (style <notification-style>)
     &key (title (false-or <string>)) (documentation (false-or <string>)) name
          (exit-style (false-or <notification-exit-style>) nil)
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (ok? <boolean>) exit-type))
  (let ((handle (dialog-owner-handle owner))))
  (let ((title (or title (dylan-select style
                :|information| => "Note"
                :|question| => "Note"
                :|warning| => "Warning"
                :|error| => "Error"
                :|serious-error| => "Error"
                :|fatal-error| => "Error")))))
  (let ((style-flag (dylan-select style
        :|information| => $mb-iconinformation
        :|question| => $mb-iconquestion
        :|warning| => $mb-iconwarning
        :|error| => $mb-iconerror
        :|serious-error| => $mb-iconerror
        :|fatal-error| => $mb-iconerror))))
  (let ((button-flag (cond (exit-style
        (dylan-select exit-style
          :|ok| => $mb-ok
          :|ok-cancel| => $mb-okcancel
          :|yes-no| => $mb-yesno
          :|yes-no-cancel| => $mb-yesnocancel))
      (t
        (dylan-select style
          :|question| => $mb-yesno
          otherwise => $mb-ok))))))
  (let ((modality (dylan-select style
        :|serious-error| => $mb-taskmodal
        :|fatal-error| => $mb-systemmodal
        otherwise => $mb-applmodal))))
  (let ((flags (%logior style-flag button-flag modality $mb-setforeground))))
  (let ((result (messagebox handle message title flags))))
  (dylan-select result
    $idyes => (values t :|yes|)
    $idno => (values nil :|no|)
    $idok => (values t :|ok|)
    $idcancel => (values nil :|cancel|)
    otherwise => (error "Unexpected return code %= from MessageBox" result)))


;/ Choose file

(defconstant $max-file-name-length 1000 (declare (dylan-type $max-file-name-length <integer>)))

(defmethod do-choose-file
    ((framem <win32-frame-manager>) (owner <sheet>)
     (direction (eql :|input|))
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          if-exists (if-does-not-exist :|ask|)
          (default (false-or <string>)) (default-type $unsupplied)
          filters default-filter (selection-mode :|single|)
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (locator (false-or (type-union <string> <sequence>)))
     (filter (false-or <integer>))))
  (ignore if-exists exit-boxes)
  (let ((handle (dialog-owner-handle owner))))
  (let ((bufsiz (* $max-file-name-length (cond ((eq selection-mode :|multiple|) 2) (t 1))))))
  (with-stack-structure buffer :: <c-string> :size bufsiz
    (with-stack-structure file :: <lpopenfilename>
      (init-open-file-name file handle buffer bufsiz
                          :direction direction
                          :selection-mode selection-mode
                          :if-does-not-exist if-does-not-exist
                          :default default
                          :default-type default-type
                          :filters filters
                          :default-filter default-filter
                          :title title)
      (let ((result (getopenfilename file))))
      (deinit-open-file-name file)
      (cond (result
        (values (parse-file-name-buffer buffer bufsiz (nfileoffset-value file) selection-mode)
               (- (nfilterindex-value file) 1)))
      (t
        (values (ensure-no-dialog-error "GetOpenFileName")
               (- (nfilterindex-value file) 1)))))))

(defmethod do-choose-file
    ((framem <win32-frame-manager>) (owner <sheet>)
     (direction (eql :|output|))
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          (if-exists :|ask|) if-does-not-exist
          (default (false-or <string>)) (default-type $unsupplied)
          filters default-filter (selection-mode :|single|)
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (locator (false-or (type-union <string> <sequence>)))
     (filter (false-or <integer>))))
  (ignore if-does-not-exist exit-boxes)
  (let ((handle (dialog-owner-handle owner))))
  (let ((bufsiz (* $max-file-name-length (cond ((eq selection-mode :|multiple|) 2) (t 1))))))
  (with-stack-structure buffer :: <c-string> :size bufsiz
    (with-stack-structure file :: <lpopenfilename>
      (init-open-file-name file handle buffer bufsiz
                          :direction direction
                          :selection-mode selection-mode
                          :if-exists if-exists
                          :default default
                          :default-type default-type
                          :filters filters
                          :default-filter default-filter
                          :title title)
      (let ((result (getsavefilename file))))
      (deinit-open-file-name file)
      (cond (result
        (values (parse-file-name-buffer buffer bufsiz (nfileoffset-value file) selection-mode)
               (- (nfilterindex-value file) 1)))
      (t
        (values (ensure-no-dialog-error "GetSaveFileName")
               (- (nfilterindex-value file) 1)))))))

(defun parse-file-name-buffer
    ((buffer <c-string>) (buffer-size <integer>) (offset <integer>) selection-mode)
 (declare (dylan-results (locator (type-union <string> <sequence>))))
  (dylan-select selection-mode
    :|single| =>
      (as <byte-string> buffer)
    :|multiple| =>
      (local (local-method copy-substring       ; like 'copy-sequence-as'...
                ((buffer <c-string>) (_start <integer>) (_end <integer>))
             (declare (dylan-results (string <byte-string>)))
              (let ((string (make <byte-string> :size (- _end _start)))) (declare (dylan-type string <byte-string>)))
              (without-bounds-checks
                (loop for i :: <integer> from _start below _end ,
                     j :: <integer> from 0 do
                  (setf (aref string j) (aref buffer i))))
              string)
            (local-method find-null            ; like 'position'...
                ((buffer <c-string>) (_start <integer>) (_end <integer>))
             (declare (dylan-results (index (false-or <integer>))))
              (block return
                (without-bounds-checks
                  (loop for i :: <integer> = _start then i + 1 ,
                       :until i = _end do
                    (when (eq (aref buffer i) #\Null)
                      (return i))))
                nil)))
      (let ((locators (make <stretchy-vector>))))
      (let ((directory (copy-substring buffer 0 offset))))
      (setf (aref directory (- (size directory) 1)) #\\)
      (let ((i offset)) (declare (dylan-type i <integer>)))
      (block break
        (loop while (< i buffer-size) do
          (let ((j (find-null buffer i buffer-size))))
          (when (or (not j) (equal j (+ i 1))) (break))    ; two nulls means we're done
          (let ((name (copy-substring buffer i j))))
          (add! locators (concatenate directory name))
          (setf i (+ j 1))))
      locators))

(defmethod init-open-file-name
    ((file <lpopenfilename>) (handle <hwnd>)
     (buffer <c-string>) (buffer-size <integer>)
     &key (direction :|input|) (title (false-or <string>))
          (if-exists :|ask|) (if-does-not-exist :|ask|)
          (default (false-or <string>)) (default-type $unsupplied)
          filters default-filter (selection-mode :|single|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (lstructsize-value file) (safe-size-of <openfilename>))
  (setf (hwndowner-value file) handle)
  (setf (hinstance-value file) (application-instance-handle))
  ; Process the filters, if any
  (let ((filter-value (as <c-string> "All Files (*.*) *.* "))) (declare (dylan-type filter-value <c-string>)))
  (when filters
    (let ((n 0)) (declare (dylan-type n <integer>)))
    (loop for filter in filters do
      (inc! n (reduce (lambda (x elt) (+ (+ x (size elt)) 1)) 0 filter)))
    (setf filter-value (make <c-string> :size n))
    (without-bounds-checks
      (let ((i 0)) (declare (dylan-type i <integer>)))
      (loop for filter in filters do
        (loop for string :: <byte-string> in filter ,
             name? = t then nil do
          (loop for j :: <integer> from 0 below size (string) do
            (setf (aref filter-value i) (aref string j))
            (inc! i))
          (setf (aref filter-value i) (cond (name? #\Null) (t #\;)))
          (inc! i))
        (setf (aref filter-value (- i 1)) #\Null))))
  ; Process default name and type
  ; 'deinit-open-file-name' will take care of releasing these
  (multiple-value-bind ((default-dir <c-string>) (default-name <c-string>)) (process-default-name default))
  (let ((default-type (process-default-type default-type))) (declare (dylan-type default-type <c-string>)))
  ; Set up filters, defaults, etc
  (let ((flags (%logior $ofn-hidereadonly        ;---*** use $OFN-SHOWHELP someday...
              $ofn-explorer
              (cond ((eq selection-mode :|multiple|) $ofn-allowmultiselect) (t 0))))))
  (let ((direction-flags (dylan-select direction
        :|input| => (cond ((eq if-exists :|ask|) $ofn-filemustexist) (t 0))
        :|output| => (cond ((eq if-does-not-exist :|ask|) $ofn-overwriteprompt) (t 0))))))
  (setf (flags-value file) (%logior flags direction-flags))
  (setf (lpstrfilter-value file) filter-value)
  (setf (nfilterindex-value file) (cond (default-filter (+ default-filter 1)) (t 1)))
  (setf (lpstrcustomfilter-value file) $null-string)
  (setf (nmaxcustfilter-value file) 0)
  (setf (lpstrfile-value file) buffer)
  (setf (aref (lpstrfile-value file) 0) (as <character> 0))
  (setf (nmaxfile-value file) buffer-size)
  (setf (lpstrfiletitle-value file) $null-string)
  (setf (nmaxfiletitle-value file) 0)
  (setf (lpstrinitialdir-value file) default-dir)
  (setf (lpstrdefext-value file) default-type)
  (setf (lpstrtitle-value file) (cond (title (as <c-string> title)) (t $null-string)))
  (setf (nfileoffset-value file) 0)
  (setf (nfileextension-value file) 0)
  (when (not (equal default-name $null-string))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below size (default-name) do
        (setf (aref (lpstrfile-value file) i) (aref default-name i)))
      (setf (aref (lpstrfile-value file) (size default-name)) (as <character> 0)))
    (destroy default-name)       ; all done with this now
  ))

; Destroy helper C strings...
(defmethod deinit-open-file-name
    ((file <lpopenfilename>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((filter (lpstrfilter-value file))))
  (let ((dir (lpstrinitialdir-value file))))
  (let ((type (lpstrdefext-value file))))
  (let ((title (lpstrtitle-value file))))
  (setf (lpstrfilter-value file) $null-string)
  (setf (lpstrinitialdir-value file) $null-string)
  (setf (lpstrdefext-value file) $null-string)
  (setf (lpstrtitle-value file) $null-string)
  (unless (equal filter $null-string) (destroy filter))
  (unless (equal dir $null-string) (destroy dir))
  (unless (equal type $null-string) (destroy type))
  (unless (equal title $null-string) (destroy title)))

(defun process-default-name
    ((name (false-or <string>)))
 (declare (dylan-results (name <c-string>) (dir <c-string>)))
  (cond (name
    (let ((backslash nil)))
    (without-bounds-checks
      (loop for i :: <integer> from size (name) - 1 to 0 by -1 ,
           :until name [i] = #\\ do
      finally (setf backslash i)))
    (cond (backslash
      (values (as <c-string> (copy-sequence name :end (+ backslash 1)))
             (as <c-string> (copy-sequence name :start (+ backslash 1)))))
    (t
      (values $null-string (as <c-string> name)))))
  (t
    (values $null-string $null-string))))

(defun process-default-type
    (type) (declare (dylan-results (type <c-string>)))
  (dylan-select type by instance?
    <string> =>
      (as <c-string> type)
    <symbol> =>
      (let ((type (or (gethash $file-type-table type) (as-lowercase (as <string> type))))))
      (as <c-string> type)
    (singleton $unsupplied) =>
      (as <c-string> " ")
    otherwise =>
      $null-string))

;---*** This should be in Locators or File-System
(define-table $file-type-table :: (equal <object-table>
  (dylan-brace (=> :|dylan| "dylan")
      (=> :|c| "c")
      (=> :|c-include| "h")
      (=> :|cpp| "cpp")
      (=> :|cpp-include| "hpp")
      (=> :|text| "text")
      (=> :|project| "hdp")
      (=> :|lid| "lid")
      (=> :|executable| "exe")
      (=> :|resource| "res")
      (=> :|library| "lib")))


;/ Choose directory

(defparameter $shell-imalloc nil (declare (dylan-type $shell-imalloc (false-or <c-interface>))))

(defun get-shell-imalloc () (declare (dylan-results (imalloc (false-or <c-interface>))))
  (unless $shell-imalloc
    (multiple-value-bind (result imalloc) (shgetmalloc))
    (when (equal result $noerror)
      (setf $shell-imalloc imalloc)))
  $shell-imalloc)

(defmethod do-choose-directory
    ((framem <win32-frame-manager>) (owner <sheet>)
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          (default (false-or <string>))
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (locator (false-or <string>))))
  (ignore exit-boxes)
  (let ((locator nil)))
  (let ((shell-imalloc (get-shell-imalloc))))
  (when shell-imalloc
    (let ((handle (dialog-owner-handle owner))))
    ; "C:\" and "C:\WINDOWS" are valid paths, but "C:\WINDOWS\"
    ; is not.  If we pass in an invalid path, the dialog silently
    ; ignores us.  For simplicity, just strip off any trailing '\\'.
    (when default
      (let ((_size (size default))))
      (let ((_end (cond ((equal (element default (- _size 1) :default nil) #\\) (- _size 1))
                  (t _size)))))
      (setf default (copy-sequence default :end _end)))
    (with-stack-structure bi :: <lpbrowseinfo>
      (with-stack-structure buffer :: <c-string> :size $max-path
        (setf title (as <c-string> (copy-sequence (or title ""))))
        (setf default (cond (default (as <c-string> default))
                   (t $null-string)))
        (setf (hwndowner-value bi) handle)
        (setf (pidlroot-value bi) (null-pointer <lpcitemidlist>))
        (setf (pszdisplayname-value bi) buffer)
        (setf (lpsztitle-value bi) title)
        (setf (ulflags-value bi) $bif-returnonlyfsdirs)
        (setf (lpfn-value bi) browse-for-folder)        (setf (lparam-value ; see below
        bi) (pointer-address default))
        (setf (iimage2-value bi) 0)
        (let ((pidlbrowse (shbrowseforfolder bi))))
        (when (shgetpathfromidlist pidlbrowse buffer)
          (setf locator (as <byte-string> buffer)))
        (imalloc/free shell-imalloc pidlbrowse)
        (unless (equal default $null-string) (destroy default))
        (unless (equal title $null-string) (destroy title)))))
  locator)

; This callback allows the dialog to open with its selection set to
; the 'default:' passed in to 'do-choose-directory'
(defmethod browse-for-folder-function
    ((handle <hwnd>)                  (; window handle
     message <message-type>)         (; type of message
     lparam <wparam-type>)          (; additional information
     lpdata <lparam-type>)) (declare (dylan-modifiers sealed))          (declare ; additional information
 (dylan-results (result <lresult-type>)))
  (ignore lparam)
  (when (and (equal message $bffm-initialized) (not (zero? lpdata)))
    (postmessage handle $bffm-setselection 1 lpdata))
  0)

(define-callback browse-for-folder :: <lpbffcallback> = browse-for-folder-function)


;/ Printer chooser

(defparameter *printer-device-mode* (make <lpdevmode>) (declare (dylan-type *printer-device-mode* <lpdevmode>)))

; Values are (printer, n-copies :: <integer>, print-to-file? :: <boolean>)
; when choosing a printer, or no values when doing print setup
;---*** This doesn't seem right!
(defmethod do-choose-printer
    ((framem <win32-frame-manager>) (owner <sheet>)
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          default setup?
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (ignore exit-boxes)
  (let ((handle (dialog-owner-handle owner))))
  (with-stack-structure print :: <lpprintdlg>
    (setf (lstructsize-value print) (safe-size-of <printdlg>))
    (setf (hwndowner-value print) handle)
    (setf (hinstance-value print) (application-instance-handle))
    (setf (hdevmode-value print) *printer-device-mode*)  (setf (hdevnames-value ;--- use 'null-pointer(<HGLOBAL>)'?
    print) (null-pointer <hglobal>))
    (setf (flags-value print) (%logior $pd-allpages
                                        $pd-collate
                                        (cond (setup? $pd-printsetup) (t 0))
                                        $pd-usedevmodecopies
                                        $pd-showhelp))
    (setf (ncopies-value print) 1)
    (cond ((printdlg print)
      (cond (setup?
        (values))
      (t
        (cond ((not (zero? (logand (flags-value print) $pd-printtofile)))
          (values nil (ncopies-value print) t))
        (t
          (values nil (ncopies-value print) nil))))))
    (t
      (ensure-no-dialog-error "PrintDlg")
      (values nil 0 nil)))))


;/ Color chooser

(defparameter *custom-colors* (make <lpcolorref> :element-count 16) (declare (dylan-type *custom-colors* <lpcolorref>)))

(defmethod do-choose-color
    ((framem <win32-frame-manager>) (owner <sheet>)
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          (default (false-or <color>))
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color (false-or <color>))))
  (ignore exit-boxes)
  (let ((handle (dialog-owner-handle owner))))
  (with-stack-structure color :: <lpchoosecolor>
    (setf (lstructsize-value color) (safe-size-of <choosecolor>))
    (setf (hwndowner-value color) handle)
    (setf (hinstance-value color) (application-instance-handle))
    (setf (rgbresult-value color) (cond (default (%color->native-color default))
                                (t $native-black)))
    (setf (flags-value color) (%logior $cc-anycolor
                                        (cond (default $cc-rgbinit) (t 0))
                                        $cc-showhelp))
    (setf (lpcustcolors-value color) *custom-colors*)
    (cond ((choosecolor color)
      (let ((colorref (rgbresult-value color))))
      (%native-color->color colorref))
    (t
      (ensure-no-dialog-error "ChooseColor")))))


;/ Text style chooser

; hughg, 1999/08/02: References to "($LF-FACESIZE - 1)" in this function
; really are correct: that constant refers to the number of characters
; allowed for the "face name" *including* the null terminator.
(defmethod do-choose-text-style
    ((framem <win32-frame-manager>) (owner <sheet>)
     &key (title (false-or <string>)) (documentation (false-or <string>))
          exit-boxes (default (false-or <text-style>))

          (fixed-width-only? <boolean>)
          (show-help? <boolean>) (show-apply? <boolean>)
          (choose-character-set? <boolean>) (choose-effects? <boolean>)
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style (false-or <text-style>))))
  (ignore exit-boxes show-apply?)
  (let ((_port (port framem))))
  (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
  (let ((handle (dialog-owner-handle owner))))
  (with-stack-structure logfont :: <lplogfont>
    (when default
      ; ---*** hughg, 1999/08/02: Note that I've hardwired the charcter-set
      ; in the following call to #"ANSI", which should get reasonable results
      ; (for English-speaking setups) but probably isn't the Right Thing.
      (multiple-value-bind ((height <integer>)
           (width <integer>)
           (escapement <integer>)
           (orientation <integer>)
           (weight <integer>)
           (italic <integer>)
           (underline <integer>)
           (strikeout <integer>)
           (charset <integer>)
           (output-precision <integer>)
           (clip-precision <integer>)
           (quality <integer>)
           (pitch-and-family <integer>)
           (face-name (limited <string> (:size (- $lf-facesize 1))))) (font-components-from-text-style _port default :|ANSI|))
      (setf (lfheight-value logfont) height)
      (setf (lfwidth-value logfont) width)
      (setf (lfescapement-value logfont) escapement)
      (setf (lforientation-value logfont) orientation)
      (setf (lfweight-value logfont) weight)
      (setf (lfitalic-value logfont) italic)
      (setf (lfunderline-value logfont) underline)
      (setf (lfstrikeout-value logfont) strikeout)
      (setf (lfcharset-value logfont) charset)
      (setf (lfoutprecision-value logfont) output-precision)
      (setf (lfclipprecision-value logfont) clip-precision)
      (setf (lfquality-value logfont) quality)
      (setf (lfpitchandfamily-value logfont) pitch-and-family)
      (loop for char in face-name ,
           i :: <integer> from 0 below ($lf-facesize - 1) do
        (setf (lffacename-array logfont i) char)
      finally
        (setf (lffacename-array logfont i) #\Null)))
    (with-stack-structure cf :: <lpchoosefont>
      (setf (lstructsize-value cf) (safe-size-of <choosefont>))
      (setf (hwndowner-value cf) handle)
      (setf (lplogfont-value ;--- hughg, 1999/08/12: This is only needed if we're using a
      ; custom dialog template, which we're not.
      ; cf.hInstance-value   := application-instance-handle();
      ;--- hughg 1999/08/12: This is only needed for printer fonts, yet
      ; the options below imply this function only shows screen fonts.
      ; cf.hDC-value         := hDC;
      cf) logfont)
      (setf (flags-value cf)
        (%logior (cond (fixed-width-only? $cf-fixedpitchonly) (t 0))
                   (cond (show-apply? $cf-apply) (t 0))
                   (cond (show-help? $cf-showhelp) (t 0))
                   (cond (choose-effects? $cf-effects) (t 0))
                   (cond (choose-character-set? 0) (t $cf-noscriptsel))
                   (cond (default $cf-inittologfontstruct) (t 0))
                   $cf-forcefontexist
                   $cf-screenfonts))
      (setf (lpszstyle-value cf) $null-string)
      (cond ((choosefont cf)
        (make-text-style-from-font _port logfont))
      (t
        (ensure-no-dialog-error "ChooseFont")))))))


;/---*** Some not yet implemented dialogs
#|
/// Find and replace dialogs

define sealed method make-find-options
    (window :: <HWND>, #key find, replace) => (options :: <LPFINDREPLACE>)
  let options :: <LPFINDREPLACE> = make(<LPFINDREPLACE>);
  lStructSize-value(options) := safe-size-of(<FINDREPLACE>);
  hwndOwner-value(options) := window;
  hInstance-value(options) := application-instance-handle();
  Flags-value(options) := $FR-NOMATCHCASE + $FR-NOWHOLEWORD;
  lpstrFindWhat-value(options) := find;
  lpstrReplaceWith-value(options) := replace | $NULL-string;
  wFindWhatLen-value(options) := size(find);
  wReplaceWithLen-value(options) := if (replace) size(replace) else 0 end;
  options
end method make-find-options;

define sealed method display-find-dialog
    (window :: <HWND>) => (ok? :: <boolean>)
  let options :: <LPFINDREPLACE> = make-find-options(window, find: "Hello");
  FindText(options)
end method display-find-dialog;

define sealed method display-replace-dialog
    (window :: <HWND>) => (ok? :: <boolean>)
  let options :: <LPFINDREPLACE>
    = make-find-options(window, find: "Hello", replace: "Goodbye");
  ReplaceText(options)
end method display-replace-dialog;
|#
