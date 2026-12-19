;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Messages

(defclass <window-message> (<object>) ((dylan-slot
  constant slot message-handle :: <hwnd> ,
    :required-init-keyword :handle) (dylan-slot
  constant slot message-id ,
    :required-init-keyword :id) (dylan-slot
  constant slot message-wparam ,
    :required-init-keyword :wparam) (dylan-slot
  constant slot message-lparam ,
    :required-init-keyword :lparam) (dylan-slot
  slot message-description :: <string> = "" ,
    :init-keyword :description)))

(define-table $message-name-table :: (equal <object-table>
  (dylan-brace (=> $wm-null "WM_NULL")
      (=> $wm-create "WM_CREATE")
      (=> $wm-destroy "WM_DESTROY")
      (=> $wm-move "WM_MOVE")
      (=> $wm-size "WM_SIZE")
      (=> $wm-activate "WM_ACTIVATE")
      (=> $wm-setfocus "WM_SETFOCUS")
      (=> $wm-killfocus "WM_KILLFOCUS")
      (=> $wm-enable "WM_ENABLE")
      (=> $wm-setredraw "WM_SETREDRAW")
      (=> $wm-settext "WM_SETTEXT")
      (=> $wm-gettext "WM_GETTEXT")
      (=> $wm-gettextlength "WM_GETTEXTLENGTH")
      (=> $wm-paint "WM_PAINT")
      (=> $wm-close "WM_CLOSE")
      (=> $wm-queryendsession "WM_QUERYENDSESSION")
      (=> $wm-quit "WM_QUIT")
      (=> $wm-queryopen "WM_QUERYOPEN")
      (=> $wm-erasebkgnd "WM_ERASEBKGND")
      (=> $wm-syscolorchange "WM_SYSCOLORCHANGE")
      (=> $wm-endsession "WM_ENDSESSION")
      (=> $wm-showwindow "WM_SHOWWINDOW")
      (=> $wm-wininichange "WM_WININICHANGE")
      (=> $wm-devmodechange "WM_DEVMODECHANGE")
      (=> $wm-activateapp "WM_ACTIVATEAPP")
      (=> $wm-fontchange "WM_FONTCHANGE")
      (=> $wm-timechange "WM_TIMECHANGE")
      (=> $wm-cancelmode "WM_CANCELMODE")
      (=> $wm-setcursor "WM_SETCURSOR")
      (=> $wm-mouseactivate "WM_MOUSEACTIVATE")
      (=> $wm-childactivate "WM_CHILDACTIVATE")
      (=> $wm-queuesync "WM_QUEUESYNC")
      (=> $wm-getminmaxinfo "WM_GETMINMAXINFO")
      (=> $wm-painticon "WM_PAINTICON")
      (=> $wm-iconerasebkgnd "WM_ICONERASEBKGND")
      (=> $wm-nextdlgctl "WM_NEXTDLGCTL")
      (=> $wm-spoolerstatus "WM_SPOOLERSTATUS")
      (=> $wm-drawitem "WM_DRAWITEM")
      (=> $wm-measureitem "WM_MEASUREITEM")
      (=> $wm-deleteitem "WM_DELETEITEM")
      (=> $wm-vkeytoitem "WM_VKEYTOITEM")
      (=> $wm-chartoitem "WM_CHARTOITEM")
      (=> $wm-setfont "WM_SETFONT")
      (=> $wm-getfont "WM_GETFONT")
      (=> $wm-sethotkey "WM_SETHOTKEY")
      (=> $wm-gethotkey "WM_GETHOTKEY")
      (=> $wm-querydragicon "WM_QUERYDRAGICON")
      (=> $wm-compareitem "WM_COMPAREITEM")
      (=> $wm-compacting "WM_COMPACTING")
      (=> $wm-windowposchanging "WM_WINDOWPOSCHANGING")
      (=> $wm-windowposchanged "WM_WINDOWPOSCHANGED")
      (=> ; $WM-POWER              => "WM_POWER",
      $wm-copydata "WM_COPYDATA")
      (=> $wm-canceljournal "WM_CANCELJOURNAL")
      (=> $wm-nccreate "WM_NCCREATE")
      (=> $wm-ncdestroy "WM_NCDESTROY")
      (=> $wm-nccalcsize "WM_NCCALCSIZE")
      (=> $wm-nchittest "WM_NCHITTEST")
      (=> $wm-ncpaint "WM_NCPAINT")
      (=> $wm-ncactivate "WM_NCACTIVATE")
      (=> $wm-getdlgcode "WM_GETDLGCODE")
      (=> $wm-ncmousemove "WM_NCMOUSEMOVE")
      (=> $wm-nclbuttondown "WM_NCLBUTTONDOWN")
      (=> $wm-nclbuttonup "WM_NCLBUTTONUP")
      (=> $wm-nclbuttondblclk "WM_NCLBUTTONDBLCLK")
      (=> $wm-ncrbuttondown "WM_NCRBUTTONDOWN")
      (=> $wm-ncrbuttonup "WM_NCRBUTTONUP")
      (=> $wm-ncrbuttondblclk "WM_NCRBUTTONDBLCLK")
      (=> $wm-ncmbuttondown "WM_NCMBUTTONDOWN")
      (=> $wm-ncmbuttonup "WM_NCMBUTTONUP")
      (=> $wm-ncmbuttondblclk "WM_NCMBUTTONDBLCLK")
      (=> $em-getsel "EM_GETSEL")
      (=> $em-setsel "EM_SETSEL")
      (=> $em-getrect "EM_GETRECT")
      (=> $em-setrect "EM_SETRECT")
      (=> $em-setrectnp "EM_SETRECTNP")
      (=> $em-scroll "EM_SCROLL")
      (=> $em-linescroll "EM_LINESCROLL")
      (=> $em-scrollcaret "EM_SCROLLCARET")
      (=> $em-getmodify "EM_GETMODIFY")
      (=> $em-setmodify "EM_SETMODIFY")
      (=> $em-getlinecount "EM_GETLINECOUNT")
      (=> $em-lineindex "EM_LINEINDEX")
      (=> $em-sethandle "EM_SETHANDLE")
      (=> $em-gethandle "EM_GETHANDLE")
      (=> $em-getthumb "EM_GETTHUMB")
      (=> $em-linelength "EM_LINELENGTH")
      (=> $em-replacesel "EM_REPLACESEL")
      (=> $em-getline "EM_GETLINE")
      (=> $em-limittext "EM_LIMITTEXT")
      (=> $em-canundo "EM_CANUNDO")
      (=> $em-undo "EM_UNDO")
      (=> $em-fmtlines "EM_FMTLINES")
      (=> $em-linefromchar "EM_LINEFROMCHAR")
      (=> $em-settabstops "EM_SETTABSTOPS")
      (=> $em-setpasswordchar "EM_SETPASSWORDCHAR")
      (=> $em-emptyundobuffer "EM_EMPTYUNDOBUFFER")
      (=> $em-getfirstvisibleline "EM_GETFIRSTVISIBLELINE")
      (=> $em-setreadonly "EM_SETREADONLY")
      (=> $em-setwordbreakproc "EM_SETWORDBREAKPROC")
      (=> $em-getwordbreakproc "EM_GETWORDBREAKPROC")
      (=> $em-getpasswordchar "EM_GETPASSWORDCHAR")
      (=> $sbm-setpos "SBM_SETPOS")
      (=> $sbm-getpos "SBM_GETPOS")
      (=> $sbm-setrange "SBM_SETRANGE")
      (=> $sbm-getrange "SBM_GETRANGE")
      (=> ; $SBM-ENABLE_ARROWS     => "SBM_ENABLE_ARROWS",
      $sbm-setrangeredraw "SBM_SETRANGEREDRAW")
      (=> $bm-getcheck "BM_GETCHECK")
      (=> $bm-setcheck "BM_SETCHECK")
      (=> $bm-getstate "BM_GETSTATE")
      (=> $bm-setstate "BM_SETSTATE")
      (=> $bm-setstyle "BM_SETSTYLE")
      (=> $wm-keydown "WM_KEYDOWN")
      (=> $wm-keyup "WM_KEYUP")
      (=> $wm-char "WM_CHAR")
      (=> $wm-deadchar "WM_DEADCHAR")
      (=> $wm-syskeydown "WM_SYSKEYDOWN")
      (=> $wm-syskeyup "WM_SYSKEYUP")
      (=> $wm-syschar "WM_SYSCHAR")
      (=> $wm-sysdeadchar "WM_SYSDEADCHAR")
      (=> ; $WM-CONVERTREQUEST     => "WM_CONVERTREQUEST",
      ; $WM-CONVERTRESULT      => "WM_CONVERTRESULT",
      ; $WM-INTERIM            => "WM_INTERIM",
      $wm-ime-startcomposition "WM_IME_STARTCOMPOSITION")
      (=> $wm-ime-endcomposition "WM_IME_ENDCOMPOSITION")
      (=> $wm-ime-composition "WM_IME_COMPOSITION")
      (=> $wm-initdialog "WM_INITDIALOG")
      (=> $wm-command "WM_COMMAND")
      (=> $wm-syscommand "WM_SYSCOMMAND")
      (=> $wm-timer "WM_TIMER")
      (=> $wm-hscroll "WM_HSCROLL")
      (=> $wm-vscroll "WM_VSCROLL")
      (=> $wm-initmenu "WM_INITMENU")
      (=> $wm-initmenupopup "WM_INITMENUPOPUP")
      (=> $wm-menuselect "WM_MENUSELECT")
      (=> $wm-menuchar "WM_MENUCHAR")
      (=> $wm-enteridle "WM_ENTERIDLE")
      (=> $wm-ctlcolormsgbox "WM_CTLCOLORMSGBOX")
      (=> $wm-ctlcoloredit "WM_CTLCOLOREDIT")
      (=> $wm-ctlcolorlistbox "WM_CTLCOLORLISTBOX")
      (=> $wm-ctlcolorbtn "WM_CTLCOLORBTN")
      (=> $wm-ctlcolordlg "WM_CTLCOLORDLG")
      (=> $wm-ctlcolorscrollbar "WM_CTLCOLORSCROLLBAR")
      (=> $wm-ctlcolorstatic "WM_CTLCOLORSTATIC")
      (=> $wm-mousefirst "WM_MOUSEFIRST")
      (=> $wm-mousemove "WM_MOUSEMOVE")
      (=> $wm-lbuttondown "WM_LBUTTONDOWN")
      (=> $wm-lbuttonup "WM_LBUTTONUP")
      (=> $wm-lbuttondblclk "WM_LBUTTONDBLCLK")
      (=> $wm-rbuttondown "WM_RBUTTONDOWN")
      (=> $wm-rbuttonup "WM_RBUTTONUP")
      (=> $wm-rbuttondblclk "WM_RBUTTONDBLCLK")
      (=> $wm-mbuttondown "WM_MBUTTONDOWN")
      (=> $wm-mbuttonup "WM_MBUTTONUP")
      (=> $wm-mbuttondblclk "WM_MBUTTONDBLCLK")
      (=> $wm-mouselast "WM_MOUSELAST")
      (=> $wm-parentnotify "WM_PARENTNOTIFY")
      (=> $wm-entermenuloop "WM_ENTERMENULOOP")
      (=> $wm-exitmenuloop "WM_EXITMENULOOP")
      (=> $wm-nextmenu "WM_NEXTMENU")
      (=> $wm-sizing "WM_SIZING")
      (=> $wm-capturechanged "WM_CAPTURECHANGED")
      (=> $wm-moving "WM_MOVING")
      (=> $wm-powerbroadcast "WM_POWERBROADCAST")
      (=> $cb-geteditsel "CB_GETEDITSEL")
      (=> $cb-limittext "CB_LIMITTEXT")
      (=> $cb-seteditsel "CB_SETEDITSEL")
      (=> $cb-addstring "CB_ADDSTRING")
      (=> $cb-deletestring "CB_DELETESTRING")
      (=> $cb-dir "CB_DIR")
      (=> $cb-getcount "CB_GETCOUNT")
      (=> $cb-getcursel "CB_GETCURSEL")
      (=> $cb-getlbtext "CB_GETLBTEXT")
      (=> $cb-getlbtextlen "CB_GETLBTEXTLEN")
      (=> $cb-insertstring "CB_INSERTSTRING")
      (=> $cb-resetcontent "CB_RESETCONTENT")
      (=> $cb-findstring "CB_FINDSTRING")
      (=> $cb-selectstring "CB_SELECTSTRING")
      (=> $cb-setcursel "CB_SETCURSEL")
      (=> $cb-showdropdown "CB_SHOWDROPDOWN")
      (=> $cb-getitemdata "CB_GETITEMDATA")
      (=> $cb-setitemdata "CB_SETITEMDATA")
      (=> $cb-getdroppedcontrolrect "CB_GETDROPPEDCONTROLRECT")
      (=> $cb-setitemheight "CB_SETITEMHEIGHT")
      (=> $cb-getitemheight "CB_GETITEMHEIGHT")
      (=> $cb-setextendedui "CB_SETEXTENDEDUI")
      (=> $cb-getextendedui "CB_GETEXTENDEDUI")
      (=> $cb-getdroppedstate "CB_GETDROPPEDSTATE")
      (=> $cb-findstringexact "CB_FINDSTRINGEXACT")
      (=> $cb-setlocale "CB_SETLOCALE")
      (=> $cb-getlocale "CB_GETLOCALE")
      (=> $stm-seticon "STM_SETICON")
      (=> $stm-geticon "STM_GETICON")
      (=> $lb-addstring "LB_ADDSTRING")
      (=> $lb-insertstring "LB_INSERTSTRING")
      (=> $lb-deletestring "LB_DELETESTRING")
      (=> $lb-selitemrangeex "LB_SELITEMRANGEEX")
      (=> $lb-resetcontent "LB_RESETCONTENT")
      (=> $lb-setsel "LB_SETSEL")
      (=> $lb-setcursel "LB_SETCURSEL")
      (=> $lb-getsel "LB_GETSEL")
      (=> $lb-getcursel "LB_GETCURSEL")
      (=> $lb-gettext "LB_GETTEXT")
      (=> $lb-gettextlen "LB_GETTEXTLEN")
      (=> $lb-getcount "LB_GETCOUNT")
      (=> $lb-selectstring "LB_SELECTSTRING")
      (=> $lb-dir "LB_DIR")
      (=> $lb-gettopindex "LB_GETTOPINDEX")
      (=> $lb-findstring "LB_FINDSTRING")
      (=> $lb-getselcount "LB_GETSELCOUNT")
      (=> $lb-getselitems "LB_GETSELITEMS")
      (=> $lb-settabstops "LB_SETTABSTOPS")
      (=> $lb-gethorizontalextent "LB_GETHORIZONTALEXTENT")
      (=> $lb-sethorizontalextent "LB_SETHORIZONTALEXTENT")
      (=> $lb-setcolumnwidth "LB_SETCOLUMNWIDTH")
      (=> $lb-addfile "LB_ADDFILE")
      (=> $lb-settopindex "LB_SETTOPINDEX")
      (=> $lb-getitemrect "LB_GETITEMRECT")
      (=> $lb-getitemdata "LB_GETITEMDATA")
      (=> $lb-setitemdata "LB_SETITEMDATA")
      (=> $lb-selitemrange "LB_SELITEMRANGE")
      (=> $lb-setanchorindex "LB_SETANCHORINDEX")
      (=> $lb-getanchorindex "LB_GETANCHORINDEX")
      (=> $lb-setcaretindex "LB_SETCARETINDEX")
      (=> $lb-getcaretindex "LB_GETCARETINDEX")
      (=> $lb-setitemheight "LB_SETITEMHEIGHT")
      (=> $lb-getitemheight "LB_GETITEMHEIGHT")
      (=> $lb-findstringexact "LB_FINDSTRINGEXACT")
      (=> $lb-setlocale "LB_SETLOCALE")
      (=> $lb-getlocale "LB_GETLOCALE")
      (=> $lb-setcount "LB_SETCOUNT")
      (=> $wm-mousemove "WM_MOUSEMOVE")
      (=> $wm-lbuttondown "WM_LBUTTONDOWN")
      (=> $wm-lbuttonup "WM_LBUTTONUP")
      (=> $wm-lbuttondblclk "WM_LBUTTONDBLCLK")
      (=> $wm-rbuttondown "WM_RBUTTONDOWN")
      (=> $wm-rbuttonup "WM_RBUTTONUP")
      (=> $wm-rbuttondblclk "WM_RBUTTONDBLCLK")
      (=> $wm-mbuttondown "WM_MBUTTONDOWN")
      (=> $wm-mbuttonup "WM_MBUTTONUP")
      (=> $wm-mbuttondblclk "WM_MBUTTONDBLCLK")
      (=> $wm-parentnotify "WM_PARENTNOTIFY")
      (=> $wm-entermenuloop "WM_ENTERMENULOOP")
      (=> $wm-exitmenuloop "WM_EXITMENULOOP")
      (=> $wm-mdicreate "WM_MDICREATE")
      (=> $wm-mdidestroy "WM_MDIDESTROY")
      (=> $wm-mdiactivate "WM_MDIACTIVATE")
      (=> $wm-mdirestore "WM_MDIRESTORE")
      (=> $wm-mdinext "WM_MDINEXT")
      (=> $wm-mdimaximize "WM_MDIMAXIMIZE")
      (=> $wm-mditile "WM_MDITILE")
      (=> $wm-mdicascade "WM_MDICASCADE")
      (=> $wm-mdiiconarrange "WM_MDIICONARRANGE")
      (=> $wm-mdigetactive "WM_MDIGETACTIVE")
      (=> $wm-mdisetmenu "WM_MDISETMENU")
      (=> $wm-entersizemove "WM_ENTERSIZEMOVE")
      (=> $wm-exitsizemove "WM_EXITSIZEMOVE")
      (=> $wm-dropfiles "WM_DROPFILES")
      (=> $wm-mdirefreshmenu "WM_MDIREFRESHMENU")
      (=> $wm-copy "WM_COPY")
      (=> $wm-paste "WM_PASTE")
      (=> $wm-clear "WM_CLEAR")
      (=> $wm-undo "WM_UNDO")
      (=> $wm-renderformat "WM_RENDERFORMAT")
      (=> $wm-renderallformats "WM_RENDERALLFORMATS")
      (=> $wm-destroyclipboard "WM_DESTROYCLIPBOARD")
      (=> $wm-drawclipboard "WM_DRAWCLIPBOARD")
      (=> $wm-paintclipboard "WM_PAINTCLIPBOARD")
      (=> $wm-vscrollclipboard "WM_VSCROLLCLIPBOARD")
      (=> $wm-sizeclipboard "WM_SIZECLIPBOARD")
      (=> $wm-askcbformatname "WM_ASKCBFORMATNAME")
      (=> $wm-changecbchain "WM_CHANGECBCHAIN")
      (=> $wm-hscrollclipboard "WM_HSCROLLCLIPBOARD")
      (=> $wm-querynewpalette "WM_QUERYNEWPALETTE")
      (=> $wm-paletteischanging "WM_PALETTEISCHANGING")
      (=> $wm-palettechanged "WM_PALETTECHANGED")
      (=> $wm-hotkey "WM_HOTKEY")
      (=> $wm-dde-initiate "WM_DDE_INITIATE")
      (=> $wm-dde-terminate "WM_DDE_TERMINATE")
      (=> $wm-dde-advise "WM_DDE_ADVISE")
      (=> $wm-dde-unadvise "WM_DDE_UNADVISE")
      (=> $wm-dde-ack "WM_DDE_ACK")
      (=> $wm-dde-data "WM_DDE_DATA")
      (=> $wm-dde-request "WM_DDE_REQUEST")
      (=> $wm-dde-poke "WM_DDE_POKE")
      (=> $wm-dde-execute "WM_DDE_EXECUTE")))

(defmethod message-name
    ((message <window-message>))
 (declare (dylan-results (name <string>)))
  (let ((id (message-id message))))
  (or (element $message-name-table id :default nil)
    (number-to-hex-string id)))

(defmethod message-window-name
    ((message <window-message>))
 (declare (dylan-results (name <string>)))
  (window-name (message-handle message)))

(defmethod message-category
    ((message <window-message>))
 (declare (dylan-results (category <symbol>)))
  (dylan-select message . message-id
    $wm-nccreate , $wm-ncdestroy , $wm-nccalcsize , $wm-nchittest ,
    $wm-ncpaint , $wm-ncactivate , "WM_NCACTIVATE" , $wm-ncmbuttonup =>
      :|non-client|
    otherwise =>
      :|general|))


;/ Messages pane

(define-pane <messages-pane>
  slot pane-handle :: (equal (false-or <hwnd>) nil) ,
    :setter %handle-setter ,
    :init-keyword :handle
  constant slot pane-hook-dll :: <hmodule> ,
    :required-init-keyword :hook-dll
  constant slot pane-all-threads? :: (equal <boolean> nil)
  constant slot pane-messages :: (equal <stretchy-object-vector>
    (make <stretchy-object-vector>))
  constant slot pane-categories :: (equal <sequence> (vector :|general|)) ,
    :init-keyword :categories
  pane (start-button pane)
    (make <push-button>
         :label "Start"
         :activate-callback (lambda (gadget)
                              (ignore gadget)
                              (start-message-logging pane)))
  pane (stop-button pane)
    (make <push-button>
         :label "Stop"
         :activate-callback (lambda (gadget)
                              (ignore gadget)
                              (stop-message-logging pane)))
  pane (messages-table pane)
    (make <table-control>
         :headings (vector "Window" "Message" "Options" "wParam" "lParam")
         :widths (vector 80 180 160 80 80)
         :items (pane-messages pane)
         :generators (vector message-window-name
                            message-name
                            message-description
                            message-wparam
                            message-lparam)
         :label-key (lambda (object)
                      (dylan-select object by instance?
                        <integer> , <machine-word> =>
                          (number-to-hex-string object)
                        otherwise =>
                          (format-to-string "%s" object)))
         :popup-menu-callback (curry display-message-popup-menu pane))
  (layout pane)
    (vertically :spacing 4
      (horizontally :spacing 4
        (start-button pane)
        (stop-button pane))
      (messages-table pane)))

(defmethod pane-handle-setter
    ((handle (false-or <hwnd>)) (pane <messages-pane>))
 (declare (dylan-results (handle (false-or <hwnd>))))
  (stop-message-logging pane)
  (setf (%handle pane) handle)
  (setf (size (pane-messages pane)) 0)
  (update-messages-table pane)
  handle)

(defmethod update-messages-table
    ((pane <messages-pane>)) (declare (dylan-results))
  (setf (gadget-items (messages-table pane))
    (pane-filtered-messages pane)))

(defmethod pane-filtered-messages
    ((pane <messages-pane>)) (declare (dylan-results (messages <sequence>)))
  (let ((messages (make <stretchy-object-vector>))) (declare (dylan-type messages <stretchy-object-vector>)))
  (let ((categories (pane-categories pane))))
  (loop for message :: <window-message> in pane . pane-messages do
    (cond ((member? (message-category message) categories)
      (add! messages message))))
  messages)

(defun record-windows-message
    ((pane <messages-pane>) (message <window-message>)) (declare (dylan-results))
  (add! (pane-messages pane) message)
  ; update-messages-table(pane)
)

(defun display-message-popup-menu
    ((pane <messages-pane>) &rest args)
  (notify-user (format-to-string "Popup!: %=" args) :owner pane))

;---*** For some reason this wasn't imported into win32-user
(define-c-function getwindowthreadprocessid inline-only
  parameter hwnd :: <hwnd>
  parameter lpdwprocessid :: <lpdword>
  result value :: <dword>
  :c-name "GetWindowThreadProcessId" , :c-modifiers "__stdcall")

(defconstant $null-lpdword (make <lpdword> :address 0))

(defun start-message-logging
    ((pane <messages-pane>)) (declare (dylan-results))
  (let ((hook-dll (pane-hook-dll pane))))
  (let ((handle (pane-handle pane))))
  (let ((thread (cond ((pane-all-threads? pane)
        0)
      (t
        (getwindowthreadprocessid handle $null-lpdword))))))
  (install-windows-hooks
    hook-dll thread
     (lambda ((message <window-message>))
       (let ((frame (sheet-frame pane))))
       (and frame (call-in-frame frame record-windows-message pane message))))
  (setf (frame-status-message (sheet-frame pane))
    (format-to-string "Collecting events for %=..."
                        (window-name handle))))

(defun stop-message-logging
    ((pane <messages-pane>)) (declare (dylan-results))
  (uninstall-windows-hooks)
  (update-messages-table pane)
  (setf (frame-status-message (sheet-frame pane)) "")))
