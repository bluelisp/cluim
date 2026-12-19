;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $desktop-window (getdesktopwindow))

;/ Basic information

(defmethod window-id
    ((handle <hwnd>))
 (declare (dylan-results id))
  (getwindowlong handle $gwl-id))

(defmethod window-valid?
    ((handle <hwnd>)) (declare (dylan-results (valid? <boolean>)))
  (and (not (null-handle? handle)) (iswindow handle)))

(defmethod ensure-window-valid
    ((handle <hwnd>)) (declare (dylan-results (handle (false-or <hwnd>))))
  (and (window-valid? handle) handle))


;/ Class name

(defmethod window-class-name
    ((handle <hwnd>)) (declare (dylan-results (name <string>)))
  (let ((length 256)))
  (let ((buffer-size (+ length 1))))
  (with-stack-structure buffer :: <c-string> :size buffer-size
    (let ((actual-length (getclassname handle buffer buffer-size))))
    (when (equal actual-length 0) (ensure-no-win32-error "GetWindowText"))
    (as <byte-string> (copy-sequence buffer :end actual-length))))

(defmethod window-class-description
    ((handle <hwnd>)) (declare (dylan-results (description <string>)))
  (let ((class (window-class-name handle))))
  (multiple-value-bind (style ext-style) (window-raw-styles handle))
  (get-window-class-description
    handle class (as <symbol> class) style ext-style))

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class <symbol>)
     style ext-style)
 (declare (dylan-results (description <string>)))
  name)


;/ Window label

(defmethod window-label
    ((handle <hwnd>)) (declare (dylan-results (title (false-or <string>))))
  (cond ((eq handle $desktop-window)
    "Desktop")
  (t
    (cond ((window-valid? handle)
      (let ((length (sendmessage handle $wm-gettextlength 0 0))))
      (cond ((> length 0)
        (let ((buffer-size (+ length 1))))
        (with-stack-structure buffer :: <c-string> :size buffer-size
          (let ((actual-length (getwindowtext handle buffer buffer-size))))
          (when (equal actual-length 0) (ensure-no-win32-error "GetWindowText"))
          (as <byte-string> buffer)))))))))

(defmethod window-name
    ((handle <hwnd>)) (declare (dylan-results (name <string>)))
  (cond (window-valid?
    (let ((label (window-label handle))))
    (cond ((and label (not (empty? label)))
      label)
    (t
      (format-to-string
        "%s: %s"
         (window-class-description handle)
         (number-to-hex-string (pointer-address handle))))))
  (t
    "[destroyed]")))


;/ Window children

(defparameter *parent* nil (declare (dylan-type *parent* (false-or <hwnd>))))
(defconstant $children (make <stretchy-vector>) (declare (dylan-type $children <stretchy-vector>)))

(define-macro <wndenumproc>-callback-wrapper
  (dylan-brace (<wndenumproc>-callback-wrapper ? new:name ? old:name)) =>
    (dylan-brace define c-callable-wrapper ? new of ? old
        parameter hwnd :: <hwnd>
        parameter lparam :: <lparam>
        result value :: <bool>
        :c-modifiers "__stdcall"
      end c-callable-wrapper))

(defmethod enum-children
    ((handle <hwnd>) lparam)
 (declare (dylan-results (value <boolean>)))
  (ignore lparam)
(funcall ;  if (window-parent(handle) = *parent*)
    add! $children handle)
;  else
;    debug-message("Non-child found during EnumChildWindows: %= [%=]",
;                  window-name(handle), handle.pointer-address)
;  end;
  t)

(define-callback wndenum-proc :: <wndenumproc> = enum-children)

(defmethod window-children
    ((handle <hwnd>)) (declare (dylan-results (children <sequence>)))
  (setf (size $children) 0)
  (setf *parent* handle)
  (cond ((window-valid? handle)
    (cond ((eq handle $desktop-window)
      (enumwindows wndenum-proc 0))
    (t
      (enumchildwindows handle wndenum-proc 0)))))
  (as <simple-object-vector> $children))

(defmethod window-has-children?
    ((handle <hwnd>)) (declare (dylan-results (has-children? <boolean>)))
  (not (null-handle? (getwindow handle $gw-child))))

(defmethod window-owner
    ((handle <hwnd>)) (declare (dylan-results (parent (false-or <hwnd>))))
  (ensure-window-valid (getwindow handle $gw-owner)))

(defmethod window-parent
    ((handle <hwnd>)) (declare (dylan-results (parent (false-or <hwnd>))))
  (ensure-window-valid (getparent handle)))

(defmethod window-next-window
    ((handle <hwnd>)) (declare (dylan-results (child (false-or <hwnd>))))
  (ensure-window-valid (getnextwindow handle $gw-hwndnext)))

(defmethod window-previous-window
    ((handle <hwnd>)) (declare (dylan-results (child (false-or <hwnd>))))
  (ensure-window-valid (getnextwindow handle $gw-hwndprev)))

(defmethod window-top-child
    ((handle <hwnd>)) (declare (dylan-results (child (false-or <hwnd>))))
  (ensure-window-valid (gettopwindow handle)))


;/ Window geometry

(defmethod get-window-edges
    ((handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (with-stack-structure rect :: <lprect>
    (getwindowrect handle rect)
    (let ((left (left-value rect))))
    (let ((top (top-value rect))))
    (let ((right (right-value rect))))
    (let ((bottom (bottom-value rect))))
    (values left top right bottom)))

(defmethod get-client-edges
    ((handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (with-stack-structure rect :: <lprect>
    (getclientrect handle rect)
    (let ((left (left-value rect))))
    (let ((top (top-value rect))))
    (let ((right (right-value rect))))
    (let ((bottom (bottom-value rect))))
    (values left top right bottom)))



;/ Menu handling

#|---*** Not ready yet...
define class <menu-item> (<object>)
  constant slot menu-item-label :: <string>,
    required-init-keyword: label:;
  constant slot menu-item-enabled? :: <boolean>,
    required-init-keyword: enabled?:;
  constant slot menu-item-checked? :: <boolean>,
    required-init-keyword: checked?:;
end class <menu-item>;

define method window-menu-bar
    (handle :: <HWND>) => (menu-bar :: false-or(<HMENU>))
  let menu = GetMenu(handle);
  ~null-handle?(menu) & menu
end method window-menu-bar;

define method menu-items
    (handle :: <HMENU>) => (items :: <sequence>)
  let count :: <integer> = GetMenuItemCount(handle);
  let items :: <vector> = make(<vector>, size: count);
  with-stack-structure (item-info :: <LPMENUITEMINFO>)
    for (index :: <integer> from 0 below count)
      GetMenuItemInfo(handle, index, 1, item-info);
      let flags = item-info.fState-value;
      items[index]
        := make(<menu-item>,
                label:    "Unknown",
                enabled?: #f,
                chcked?:  #f)
    end
  end;
  items
end method menu-items;
|#


/// Styles

(defconstant $basic-styles (vector (pair $ws-border "WS_BORDER")
           (pair $ws-caption "WS_CAPTION")
           (pair $ws-child "WS_CHILD")
           (pair $ws-childwindow "WS_CHILDWINDOW")
           (pair $ws-clipchildren "WS_CLIPCHILDREN")
           (pair $ws-clipsiblings "WS_CLIPSIBLINGS")
           (pair $ws-disabled "WS_DISABLED")
           (pair $ws-dlgframe "WS_DLGFRAME")
           (pair $ws-group "WS_GROUP")
           (pair $ws-hscroll "WS_HSCROLL")
           (pair $ws-iconic "WS_ICONIC")
           (pair $ws-maximize "WS_MAXIMIZE")
           (pair $ws-maximizebox "WS_MAXIMIZEBOX")
           (pair $ws-minimize "WS_MINIMIZE")
           (pair $ws-minimizebox "WS_MINIMIZEBOX")
           (pair $ws-maximize "WS_MAXIMIZE")
           (pair $ws-overlapped "WS_OVERLAPPED")
           (pair $ws-overlappedwindow "WS_OVERLAPPEDWINDOW")
           (pair $ws-popup "WS_POPUP")
           (pair $ws-popupwindow "WS_POPUPWINDOW")
           (pair $ws-sizebox "WS_SIZEBOX")
           (pair $ws-sysmenu "WS_SYSMENU")
           (pair $ws-tabstop "WS_TABSTOP")
           (pair $ws-thickframe "WS_THICKFRAME")
           (pair $ws-tiled "WS_TILED")
           (pair $ws-tiledwindow "WS_TILEDWINDOW")
           (pair $ws-visible "WS_VISIBLE")
           (pair $ws-vscroll "WS_VSCROLL")))

(defconstant $extended-styles (vector (pair $ws-ex-acceptfiles "WS_EX_ACCEPTFILES")
           (pair $ws-ex-appwindow "WS_EX_APPWINDOW")
           (pair $ws-ex-clientedge "WS_EX_CLIENTEDGE")
           (pair $ws-ex-contexthelp "WS_EX_CONTEXTHELP")
           (pair $ws-ex-controlparent "WS_EX_CONTROLPARENT")
           (pair $ws-ex-dlgmodalframe "WS_EX_DLGMODALFRAME")
           (funcall ; NT 5.0 options
           ; pair($WS-EX-LAYERED,          "WS_EX_LAYERED"),
           ; pair($WS-EX-LAYOUTRTL,        "WS_EX_LAYOUTRTL"),
           pair $ws-ex-left "WS_EX_LEFT")
           (pair $ws-ex-leftscrollbar "WS_EX_LEFTSCROLLBAR")
           (pair $ws-ex-ltrreading "WS_EX_LTRREADING")
           (pair $ws-ex-mdichild "WS_EX_MDICHILD")
           (funcall ; NT 5.0 options
           ; pair($WS-EX-NOACTIVATE,        "WS_EX_NOACTIVATE"),
           ; pair($WS-EX-NOINHERITLAYOUT,  "WS_EX_NOINHERITLAYOUT"),
           pair $ws-ex-noparentnotify "WS_EX_NOPARENTNOTIFY")
           (pair $ws-ex-overlappedwindow "WS_EX_OVERLAPPEDWINDOW")
           (pair $ws-ex-palettewindow "WS_EX_PALETTEWINDOW")
           (pair $ws-ex-right "WS_EX_RIGHT")
           (pair $ws-ex-rightscrollbar "WS_EX_RIGHTSCROLLBAR")
           (pair $ws-ex-rtlreading "WS_EX_RTLREADING")
           (pair $ws-ex-staticedge "WS_EX_STATICEDGE")
           (pair $ws-ex-toolwindow "WS_EX_TOOLWINDOW")
           (pair $ws-ex-topmost "WS_EX_TOPMOST")
           (pair $ws-ex-transparent "WS_EX_TRANSPARENT")
           (pair $ws-ex-windowedge "WS_EX_WINDOWEDGE")))

(defmethod window-raw-styles
    ((handle <hwnd>))
 (declare (dylan-results style extended-style))
  (values (getwindowlong handle $gwl-style)
         (getwindowlong handle $gwl-exstyle)))

(defmethod window-styles
    ((handle <hwnd>))
 (declare (dylan-results (styles <sequence>)))
  (multiple-value-bind (style ext-style) (window-raw-styles handle))
  (decode-window-styles handle style $basic-styles))

(defmethod window-extended-styles
    ((handle <hwnd>))
 (declare (dylan-results (styles <sequence>)))
  (multiple-value-bind (style ext-style) (window-raw-styles handle))
  (decode-window-styles handle style $extended-styles))

(defmethod window-class-styles
    ((handle <hwnd>))
 (declare (dylan-results (styles <sequence>)))
  (multiple-value-bind (style ext-style) (window-raw-styles handle))
  (let ((class (as <symbol> (window-class-name handle)))))
  (let ((style-info (window-class-style-info handle class))))
  (decode-window-styles handle style style-info))

(defmethod window-class-style-info
    ((handle <hwnd>) (class <symbol>))
 (declare (dylan-results (styles <sequence>)))
  (vector))

(defmethod decode-window-styles
    ((handle <hwnd>) style (style-info <sequence>))
 (declare (dylan-results (styles <sequence>)))
  (let ((styles (make <stretchy-vector>))))
  (let ((mw/zero (as <machine-word> 0))))
  (loop for info :: <pair> in style-info do
    (let ((flag (head info))))
    (let ((name (tail info))))
    (add! styles name)
    (add! styles (flag-set? flag style)))
  styles)


;/ Button class information

(defconstant $button-styles (vector (pair $bs-3state "BS_3STATE")
           (pair $bs-auto3state "BS_AUTO3STATE")
           (pair $bs-autocheckbox "BS_AUTOCHECKBOX")
           (pair $bs-autoradiobutton "BS_AUTORADIOBUTTON")
           (pair $bs-bitmap "BS_BITMAP")
           (pair $bs-bottom "BS_BOTTOM")
           (pair $bs-center "BS_CENTER")
           (pair $bs-checkbox "BS_CHECKBOX")
           (pair $bs-defpushbutton "BS_DEFPUSHBUTTON")
           (pair $bs-flat "BS_FLAT")
           (pair $bs-groupbox "BS_GROUPBOX")
           (pair $bs-icon "BS_ICON")
           (pair $bs-left "BS_LEFT")
           (pair $bs-lefttext "BS_LEFTTEXT")
           (pair $bs-multiline "BS_MULTILINE")
           (pair $bs-notify "BS_NOTIFY")
           (pair $bs-ownerdraw "BS_OWNERDRAW")
           (pair $bs-pushbutton "BS_PUSHBUTTON")
           (pair $bs-pushlike "BS_PUSHLIKE")
           (pair $bs-radiobutton "BS_RADIOBUTTON")
           (pair $bs-right "BS_RIGHT")
           (pair $bs-rightbutton "BS_RIGHTBUTTON")
           (pair $bs-text "BS_TEXT")
           (pair $bs-top "BS_TOP")
           (funcall ; Now obsolete
           ; pair($BS-USERBUTTON,     "BS_USERBUTTON"),
           pair $bs-vcenter "BS_VCENTER")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|button|)))
 (declare (dylan-results (styles <sequence>)))
  $button-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|button|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  (dylan-case
    (flag-set? $bs-groupbox style) => "Group Box"
    (flag-set? $bs-checkbox style) => "Check Box"
    (flag-set? $bs-radiobutton style) => "Radio Button"
    (flag-set? $bs-pushbutton style) => "Push Button"
    (flag-set? $bs-defpushbutton style) => "Push Button"
    otherwise => "Button"))


;/ Combo box class information

(defconstant $combo-box-styles (vector (pair $cbs-autohscroll "CBS_AUTOHSCROLL")
           (pair $cbs-disablenoscroll "CBS_DISABLENOSCROLL")
           (pair $cbs-dropdown "CBS_DROPDOWN")
           (pair $cbs-dropdownlist "CBS_DROPDOWNLIST")
           (pair $cbs-hasstrings "CBS_HASSTRINGS")
           (pair $cbs-lowercase "CBS_LOWERCASE")
           (pair $cbs-nointegralheight "CBS_NOINTEGRALHEIGHT")
           (pair $cbs-oemconvert "CBS_OEMCONVERT")
           (pair $cbs-ownerdrawfixed "CBS_OWNERDRAWFIXED")
           (pair $cbs-ownerdrawvariable "CBS_OWNERDRAWVARIABLE")
           (pair $cbs-simple "CBS_SIMPLE")
           (pair $cbs-sort "CBS_SORT")
           (pair $cbs-uppercase "CBS_UPPERCASE")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|combobox|)))
 (declare (dylan-results (styles <sequence>)))
  $combo-box-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|combobox|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  (dylan-case
    (flag-set? $cbs-dropdownlist style) => "Drop Down List"
    (flag-set? $cbs-dropdown style) => "Drop Down Combo Box"
    otherwise => "Combo Box"))


;/ Edit control class information

(defconstant $edit-control-styles (vector (pair $es-autohscroll "ES_AUTOHSCROLL")
           (pair $es-autovscroll "ES_AUTOVSCROLL")
           (pair $es-center "ES_CENTER")
           (pair $es-left "ES_LEFT")
           (pair $es-lowercase "ES_LOWERCASE")
           (pair $es-multiline "ES_MULTILINE")
           (pair $es-nohidesel "ES_NOHIDESEL")
           (pair $es-number "ES_NUMBER")
           (pair $es-oemconvert "ES_OEMCONVERT")
           (pair $es-password "ES_PASSWORD")
           (pair $es-readonly "ES_READONLY")
           (pair $es-right "ES_RIGHT")
           (pair $es-uppercase "ES_UPPERCASE")
           (pair $es-wantreturn "ES_WANTRETURN")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|edit|)))
 (declare (dylan-results (styles <sequence>)))
  $edit-control-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|edit|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  (dylan-case
    (flag-set? $es-password style) => "Password Edit Control"
    (flag-set? $es-multiline style) => "Multiline Edit Control"
    otherwise => "Edit Control"))


;/ List box class information

(defconstant $list-box-styles (vector (pair $lbs-disablenoscroll "LBS_DISABLENOSCROLL")
           (pair $lbs-extendedsel "LBS_EXTENDEDSEL")
           (pair $lbs-hasstrings "LBS_HASSTRINGS")
           (pair $lbs-multicolumn "LBS_MULTICOLUMN")
           (pair $lbs-multiplesel "LBS_MULTIPLESEL")
           (pair $lbs-nodata "LBS_NODATA")
           (pair $lbs-nointegralheight "LBS_NOINTEGRALHEIGHT")
           (pair $lbs-noredraw "LBS_NOREDRAW")
           (pair $lbs-nosel "LBS_NOSEL")
           (pair $lbs-notify "LBS_NOTIFY")
           (pair $lbs-ownerdrawfixed "LBS_OWNERDRAWFIXED")
           (pair $lbs-ownerdrawvariable "LBS_OWNERDRAWVARIABLE")
           (pair $lbs-sort "LBS_SORT")
           (pair $lbs-standard "LBS_STANDARD")
           (pair $lbs-usetabstops "LBS_USETABSTOPS")
           (pair $lbs-wantkeyboardinput "LBS_WANTKEYBOARDINPUT")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|listbox|)))
 (declare (dylan-results (styles <sequence>)))
  $list-box-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|listbox|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  "List Box")


;/ Scroll bar class information

(defconstant $scroll-bar-styles (vector (pair $sbs-bottomalign "SBS_BOTTOMALIGN")
           (pair $sbs-horz "SBS_HORZ")
           (pair $sbs-leftalign "SBS_LEFTALIGN")
           (pair $sbs-rightalign "SBS_RIGHTALIGN")
           (pair $sbs-sizebox "SBS_SIZEBOX")
           (pair $sbs-sizeboxbottomrightalign "SBS_SIZEBOXBOTTOMRIGHTALIGN")
           (pair $sbs-sizeboxtopleftalign "SBS_SIZEBOXTOPLEFTALIGN")
           (pair $sbs-sizegrip "SBS_SIZEGRIP")
           (pair $sbs-topalign "SBS_TOPALIGN")
           (pair $sbs-vert "SBS_VERT")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|scrollbar|)))
 (declare (dylan-results (styles <sequence>)))
  $scroll-bar-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|scrollbar|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  (dylan-case
    (flag-set? $sbs-horz style) => "Horizontal Scroll Bar"
    (flag-set? $sbs-vert style) => "Vertical Scroll Bar"
    otherwise => "Scroll Bar"))


;/ Static class information

(defconstant $static-styles (vector (pair $ss-bitmap "SS_BITMAP")
           (pair $ss-blackframe "SS_BLACKFRAME")
           (pair $ss-blackrect "SS_BLACKRECT")
           (pair $ss-center "SS_CENTER")
           (pair $ss-centerimage "SS_CENTERIMAGE")
           (pair $ss-endellipsis "SS_ENDELLIPSIS")
           (pair $ss-enhmetafile "SS_ENHMETAFILE")
           (pair $ss-etchedframe "SS_ETCHEDFRAME")
           (pair $ss-etchedhorz "SS_ETCHEDHORZ")
           (pair $ss-etchedvert "SS_ETCHEDVERT")
           (pair $ss-grayframe "SS_GRAYFRAME")
           (pair $ss-grayrect "SS_GRAYRECT")
           (pair $ss-icon "SS_ICON")
           (pair $ss-left "SS_LEFT")
           (pair $ss-leftnowordwrap "SS_LEFTNOWORDWRAP")
           (pair $ss-noprefix "SS_NOPREFIX")
           (pair $ss-notify "SS_NOTIFY")
           (pair $ss-ownerdraw "SS_OWNERDRAW")
           (pair $ss-pathellipsis "SS_PATHELLIPSIS")
           (pair $ss-realsizeimage "SS_REALSIZEIMAGE")
           (pair $ss-right "SS_RIGHT")
           (pair $ss-rightjust "SS_RIGHTJUST")
           (pair $ss-simple "SS_SIMPL")
           (pair $ss-sunken "SS_SUNKEN")
           (pair $ss-whiteframe "SS_WHITEFRAME")
           (pair $ss-whiterect "SS_WHITERECT")
           (pair $ss-wordellipsis "SS_WORDELLIPSIS")))

(defmethod window-class-style-info
    ((handle <hwnd>) (class (eql :|static|)))
 (declare (dylan-results (styles <sequence>)))
  $static-styles)

(defmethod get-window-class-description
    ((handle <hwnd>) (name <string>) (class (eql :|static|))
     style ext-style)
 (declare (dylan-results (description <string>)))
  (dylan-case
    (flag-set? $ss-bitmap style) => "Static Bitmap"
    (flag-set? $ss-icon style) => "Static Icon"
    (flag-set? $ss-ownerdraw style) => "Static Owner-drawn"
    otherwise => "Static Text"))
