;;; Module:    Win32-duim
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-c-struct <rect>
  sealed inline-only slot left-value :: <long>
  sealed inline-only slot top-value :: <long>
  sealed inline-only slot right-value :: <long>
  sealed inline-only slot bottom-value :: <long>
  :pointer-type-name <lprect>
  :c-name "struct tagRECT")
(define-domain make sealed singleton (<lprect>))
(define-domain initialize sealed <lprect>)

(define-c-struct w/<point>
  sealed inline-only slot x-value :: <long>
  sealed inline-only slot y-value :: <long>
  :pointer-type-name <lppoint>
  :c-name "struct tagPOINT")
(define-domain make sealed singleton (<lppoint>))
(define-domain initialize sealed <lppoint>)

(define-c-struct <pointl>
  sealed inline-only slot x-value :: <long>
  sealed inline-only slot y-value :: <long>
  :pointer-type-name <lppointl>
  :c-name "struct _POINTL")
(define-domain make sealed singleton (<lppointl>))
(define-domain initialize sealed <lppointl>)

(define-c-struct <size>
  sealed inline-only slot cx-value :: <long>
  sealed inline-only slot cy-value :: <long>
  :pointer-type-name <lpsize>
  :c-name "struct tagSIZE")
(define-domain make sealed singleton (<lpsize>))
(define-domain initialize sealed <lpsize>)

(define-c-struct <points>
  sealed inline-only slot x-value :: <short>
  sealed inline-only slot y-value :: <short>
  :pointer-type-name <lppoints>
  :c-name "struct tagPOINTS")
(define-domain make sealed singleton (<lppoints>))
(define-domain initialize sealed <lppoints>)

(define-c-struct <logfonta>
  sealed inline-only slot lfheight-value :: <long>
  sealed inline-only slot lfwidth-value :: <long>
  sealed inline-only slot lfescapement-value :: <long>
  sealed inline-only slot lforientation-value :: <long>
  sealed inline-only slot lfweight-value :: <long>
  sealed inline-only slot lfitalic-value :: <c-byte>
  sealed inline-only slot lfunderline-value :: <c-byte>
  sealed inline-only slot lfstrikeout-value :: <c-byte>
  sealed inline-only slot lfcharset-value :: <c-byte>
  sealed inline-only slot lfoutprecision-value :: <c-byte>
  sealed inline-only slot lfclipprecision-value :: <c-byte>
  sealed inline-only slot lfquality-value :: <c-byte>
  sealed inline-only slot lfpitchandfamily-value :: <c-byte>
  sealed inline-only array slot lffacename-array :: <char> ,
        :length $lf-facesize , :address-getter lffacename-value
  :pointer-type-name <lplogfont>
  :c-name "struct tagLOGFONTA")
(define-domain make sealed singleton (<lplogfont>))
(define-domain initialize sealed <lplogfont>)

(define-c-struct <devmodea>
  sealed inline-only array slot dmdevicename-array :: <c-byte> ,
        :length $cchdevicename , :address-getter dmdevicename-value
  sealed inline-only slot dmspecversion-value :: <word>
  sealed inline-only slot dmdriverversion-value :: <word>
  sealed inline-only slot dmsize-value :: <word>
  sealed inline-only slot dmdriverextra-value :: <word>
  sealed inline-only slot dmfields-value :: <dword>
  sealed inline-only slot u-value :: <u%2>
  sealed inline-only slot dmscale-value :: <c-short>
  sealed inline-only slot dmcopies-value :: <c-short>
  sealed inline-only slot dmdefaultsource-value :: <c-short>
  sealed inline-only slot dmprintquality-value :: <c-short>
  sealed inline-only slot dmcolor-value :: <c-short>
  sealed inline-only slot dmduplex-value :: <c-short>
  sealed inline-only slot dmyresolution-value :: <c-short>
  sealed inline-only slot dmttoption-value :: <c-short>
  sealed inline-only slot dmcollate-value :: <c-short>
  sealed inline-only array slot dmformname-array :: <c-byte> ,
        :length $cchformname , :address-getter dmformname-value
  sealed inline-only slot dmlogpixels-value :: <word>
  sealed inline-only slot dmbitsperpel-value :: <dword>
  sealed inline-only slot dmpelswidth-value :: <dword>
  sealed inline-only slot dmpelsheight-value :: <dword>
  sealed inline-only slot dmdisplayflags-value :: <dword>
  sealed inline-only slot dmdisplayfrequency-value :: <dword>
  sealed inline-only slot dmicmmethod-value :: <dword>
  sealed inline-only slot dmicmintent-value :: <dword>
  sealed inline-only slot dmmediatype-value :: <dword>
  sealed inline-only slot dmdithertype-value :: <dword>
  sealed inline-only slot dmreserved1 :: <dword>
  sealed inline-only slot dmreserved2 :: <dword>
  :pointer-type-name <lpdevmode>
  :c-name "struct _devicemodeA")
(define-domain make sealed singleton (<lpdevmode>))
(define-domain initialize sealed <lpdevmode>)

(define-c-struct <bitmap>
  sealed inline-only slot bmtype-value :: <long>
  sealed inline-only slot bmwidth-value :: <long>
  sealed inline-only slot bmheight-value :: <long>
  sealed inline-only slot bmwidthbytes-value :: <long>
  sealed inline-only slot bmplanes-value :: <word>
  sealed inline-only slot bmbitspixel-value :: <word>
  sealed inline-only slot bmbits-value :: <lpvoid>
  :pointer-type-name <lpbitmap>
  :c-name "struct tagBITMAP")
(define-domain make sealed singleton (<lpbitmap>))
(define-domain initialize sealed <lpbitmap>)

(define-c-struct <textmetrica>
  sealed inline-only slot tmheight-value :: <long>
  sealed inline-only slot tmascent-value :: <long>
  sealed inline-only slot tmdescent-value :: <long>
  sealed inline-only slot tminternalleading-value :: <long>
  sealed inline-only slot tmexternalleading-value :: <long>
  sealed inline-only slot tmavecharwidth-value :: <long>
  sealed inline-only slot tmmaxcharwidth-value :: <long>
  sealed inline-only slot tmweight-value :: <long>
  sealed inline-only slot tmoverhang-value :: <long>
  sealed inline-only slot tmdigitizedaspectx-value :: <long>
  sealed inline-only slot tmdigitizedaspecty-value :: <long>
  sealed inline-only slot tmfirstchar-value :: <c-byte>
  sealed inline-only slot tmlastchar-value :: <c-byte>
  sealed inline-only slot tmdefaultchar-value :: <c-byte>
  sealed inline-only slot tmbreakchar-value :: <c-byte>
  sealed inline-only slot tmitalic-value :: <c-byte>
  sealed inline-only slot tmunderlined-value :: <c-byte>
  sealed inline-only slot tmstruckout-value :: <c-byte>
  sealed inline-only slot tmpitchandfamily-value :: <c-byte>
  sealed inline-only slot tmcharset-value :: <c-byte>
  :pointer-type-name <lptextmetric>
  :c-name "struct tagTEXTMETRICA")
(define-domain make sealed singleton (<lptextmetric>))
(define-domain initialize sealed <lptextmetric>)

(define-c-struct <logbrush>
  sealed inline-only slot lbstyle-value :: <uint>
  sealed inline-only slot lbcolor-value :: <colorref>
  sealed inline-only slot lbhatch-value :: <long>
  :pointer-type-name <lplogbrush>
  :c-name "struct tagLOGBRUSH")
(define-domain make sealed singleton (<lplogbrush>))
(define-domain initialize sealed <lplogbrush>)

(define-c-struct <s%1>
  sealed inline-only slot dmorientation-value :: <c-short>
  sealed inline-only slot dmpapersize-value :: <c-short>
  sealed inline-only slot dmpaperlength-value :: <c-short>
  sealed inline-only slot dmpaperwidth-value :: <c-short>)

(define-c-union <u%2>
  sealed inline-only slot u-value :: <s%1>
  sealed inline-only slot dmposition-value :: <pointl>)

(define-c-struct <overlapped>
  sealed inline-only slot internal-value :: <dword>
  sealed inline-only slot internalhigh-value :: <dword>
  sealed inline-only slot offset-value :: <dword>
  sealed inline-only slot offsethigh-value :: <dword>
  sealed inline-only slot hevent-value :: <handle>
  :pointer-type-name <lpoverlapped>
  :c-name "struct _OVERLAPPED")
(define-domain make sealed singleton (<lpoverlapped>))
(define-domain initialize sealed <lpoverlapped>)


(define-c-struct <systemtime>
  sealed inline-only slot wyear-value :: <word>
  sealed inline-only slot wmonth-value :: <word>
  sealed inline-only slot wdayofweek-value :: <word>
  sealed inline-only slot wday-value :: <word>
  sealed inline-only slot whour-value :: <word>
  sealed inline-only slot wminute-value :: <word>
  sealed inline-only slot wsecond-value :: <word>
  sealed inline-only slot wmilliseconds-value :: <word>
  :pointer-type-name <lpsystemtime>
  :c-name "struct _SYSTEMTIME")
(define-domain make sealed singleton (<lpsystemtime>))
(define-domain initialize sealed <lpsystemtime>)

(define-c-struct <startupinfoa>
  sealed inline-only slot cb-value :: <dword>
  sealed inline-only slot lpreserved :: <lpstr>
  sealed inline-only slot lpdesktop-value :: <lpstr>
  sealed inline-only slot lptitle-value :: <lpstr>
  sealed inline-only slot dwx-value :: <dword>
  sealed inline-only slot dwy-value :: <dword>
  sealed inline-only slot dwxsize-value :: <dword>
  sealed inline-only slot dwysize-value :: <dword>
  sealed inline-only slot dwxcountchars-value :: <dword>
  sealed inline-only slot dwycountchars-value :: <dword>
  sealed inline-only slot dwfillattribute-value :: <dword>
  sealed inline-only slot dwflags-value :: <dword>
  sealed inline-only slot wshowwindow-value :: <word>
  sealed inline-only slot cbreserved2 :: <word>
  sealed inline-only slot lpreserved2 :: <lpbyte>
  sealed inline-only slot hstdinput-value :: <handle>
  sealed inline-only slot hstdoutput-value :: <handle>
  sealed inline-only slot hstderror-value :: <handle>
  :pointer-type-name <lpstartupinfo>
  :c-name "struct _STARTUPINFOA")
(define-domain make sealed singleton (<lpstartupinfo>))
(define-domain initialize sealed <lpstartupinfo>)

(define-c-struct <osversioninfo>
  sealed inline-only slot dwosversioninfosize-value :: <dword>
  sealed inline-only slot dwmajorversion-value :: <dword>
  sealed inline-only slot dwminorversion-value :: <dword>
  sealed inline-only slot dwbuildnumber-value :: <dword>
  sealed inline-only slot dwplatformid-value :: <dword>
  sealed inline-only array slot szcsdversion-array :: <char> ,
        :length 128 , :address-getter szcsdversion-value
  :pointer-type-name <lposversioninfo>
  :c-name "struct _OSVERSIONINFOA")
(define-domain make sealed singleton (<lposversioninfo>))
(define-domain initialize sealed <lposversioninfo>)

(define-c-struct <minmaxinfo>
  sealed inline-only slot ptreserved :: w/<point>
  sealed inline-only slot ptmaxsize-value :: w/<point>
  sealed inline-only slot ptmaxposition-value :: w/<point>
  sealed inline-only slot ptmintracksize-value :: w/<point>
  sealed inline-only slot ptmaxtracksize-value :: w/<point>
  :pointer-type-name <lpminmaxinfo>
  :c-name "struct tagMINMAXINFO")
(define-domain make sealed singleton (<lpminmaxinfo>))
(define-domain initialize sealed <lpminmaxinfo>)

(define-c-struct <accel>
  sealed inline-only slot fvirt-value :: <c-byte>
  sealed inline-only slot key-value :: <word>
  sealed inline-only slot cmd-value :: <word>
  :pointer-type-name <lpaccel>
  :c-name "struct tagACCEL")
(define-domain make sealed singleton (<lpaccel>))
(define-domain initialize sealed <lpaccel>)

(define-c-struct <paintstruct>
  sealed inline-only slot hdc-value :: <hdc>
  sealed inline-only slot ferase-value :: <bool>
  sealed inline-only slot rcpaint-value :: <rect>
  sealed inline-only slot frestore-value :: <bool>
  sealed inline-only slot fincupdate-value :: <bool>
  sealed inline-only array slot rgbreserved-array :: <c-byte> ,
        :length 32 , :address-getter rgbreserved-value
  :pointer-type-name <lppaintstruct>
  :c-name "struct tagPAINTSTRUCT")
(define-domain make sealed singleton (<lppaintstruct>))
(define-domain initialize sealed <lppaintstruct>)

(define-c-struct <nmhdr>
  sealed inline-only slot hwndfrom-value :: <hwnd>
  sealed inline-only slot idfrom-value :: <uint>
  sealed inline-only slot code-value :: <uint>
  :pointer-type-name <lpnmhdr>
  :c-name "struct tagNMHDR")
(define-domain make sealed singleton (<lpnmhdr>))
(define-domain initialize sealed <lpnmhdr>)

(define-c-struct <dlgtemplate>
  sealed inline-only slot style-value :: <dword>
  sealed inline-only slot dwextendedstyle-value :: <dword>
  sealed inline-only slot cdit-value :: <word>
  sealed inline-only slot x-value :: <c-short>
  sealed inline-only slot y-value :: <c-short>
  sealed inline-only slot cx-value :: <c-short>
  sealed inline-only slot cy-value :: <c-short>
  :pack 2
  :pointer-type-name <lpdlgtemplate>)
(define-domain make sealed singleton (<lpdlgtemplate>))
(define-domain initialize sealed <lpdlgtemplate>)

(define-c-struct <dlgitemtemplate>
  sealed inline-only slot style-value :: <dword>
  sealed inline-only slot dwextendedstyle-value :: <dword>
  sealed inline-only slot x-value :: <c-short>
  sealed inline-only slot y-value :: <c-short>
  sealed inline-only slot cx-value :: <c-short>
  sealed inline-only slot cy-value :: <c-short>
  sealed inline-only slot id-value :: <word>
  :pack 2
  :pointer-type-name <lpdlgitemtemplate>)
(define-domain make sealed singleton (<lpdlgitemtemplate>))
(define-domain initialize sealed <lpdlgitemtemplate>)

(define-c-struct <menuiteminfo>
  sealed inline-only slot cbsize-value :: <uint>
  sealed inline-only slot fmask-value :: <uint>
  sealed inline-only slot ftype-value :: <uint>
  sealed inline-only slot fstate-value :: <uint>
  sealed inline-only slot wid-value :: <uint>
  sealed inline-only slot hsubmenu-value :: <hmenu>
  sealed inline-only slot hbmpchecked-value :: <hbitmap>
  sealed inline-only slot hbmpunchecked-value :: <hbitmap>
  sealed inline-only slot dwitemdata-value :: <dword>
  sealed inline-only slot dwtypedata-value :: <lpstr>
  sealed inline-only slot cch-value :: <uint>
  :pointer-type-name <lpmenuiteminfo>
  :c-name "struct tagMENUITEMINFOA")
(define-domain make sealed singleton (<lpmenuiteminfo>))
(define-domain initialize sealed <lpmenuiteminfo>)

(define-c-struct <iconinfo>
  sealed inline-only slot ficon-value :: <bool>
  sealed inline-only slot xhotspot-value :: <dword>
  sealed inline-only slot yhotspot-value :: <dword>
  sealed inline-only slot hbmmask-value :: <hbitmap>
  sealed inline-only slot hbmcolor-value :: <hbitmap>
  :pointer-type-name <lpiconinfo>
  :c-name "struct _ICONINFO")
(define-domain make sealed singleton (<lpiconinfo>))
(define-domain initialize sealed <lpiconinfo>)

(define-c-struct <scrollinfo>
  sealed inline-only slot cbsize-value :: <uint>
  sealed inline-only slot fmask-value :: <uint>
  sealed inline-only slot nmin-value :: <c-int>
  sealed inline-only slot nmax-value :: <c-int>
  sealed inline-only slot npage-value :: <uint>
  sealed inline-only slot npos-value :: <c-int>
  sealed inline-only slot ntrackpos-value :: <c-int>
  :pointer-type-name <lpscrollinfo>
  :c-name "struct tagSCROLLINFO")
(define-domain make sealed singleton (<lpscrollinfo>))
(define-domain initialize sealed <lpscrollinfo>)
(defconstant <lpcscrollinfo> #| const |# <lpscrollinfo> (declare (dylan-modifiers inline)))

(define-c-struct <wndclassa>
  sealed inline-only slot style-value :: <uint>
  sealed inline-only slot lpfnwndproc-value :: <c-function-pointer>
  sealed inline-only slot cbclsextra-value :: <c-int>
  sealed inline-only slot cbwndextra-value :: <c-int>
  sealed inline-only slot hinstance-value :: <hinstance>
  sealed inline-only slot hicon-value :: <hicon>
  sealed inline-only slot hcursor-value :: <hcursor>
  sealed inline-only slot hbrbackground-value :: <hbrush>
  sealed inline-only slot lpszmenuname-value :: <lpcstr>
  sealed inline-only slot lpszclassname-value :: <lpcstr>
  :pointer-type-name <pwndclass>
  :c-name "struct tagWNDCLASSA")
(define-domain make sealed singleton (<lpwndclassa>))
(define-domain initialize sealed <lpwndclassa>)
(defconstant <lpwndclassa> <pwndclass> (declare (dylan-modifiers inline)))

(define-c-struct <msg>
  sealed inline-only slot hwnd-value :: <hwnd>
  sealed inline-only slot message-value :: <uint>
  sealed inline-only slot wparam-value :: <wparam>
  sealed inline-only slot lparam-value :: <lparam>
  sealed inline-only slot time-value :: <dword>
  sealed inline-only slot pt-value :: w/<point>
  :pointer-type-name <lpmsg>
  :c-name "struct tagMSG")
(define-domain make sealed singleton (<lpmsg>))
(define-domain initialize sealed <lpmsg>)

(define-c-struct <openfilename>
  sealed inline-only slot lstructsize-value :: <dword>
  sealed inline-only slot hwndowner-value :: <hwnd>
  sealed inline-only slot hinstance-value :: <hinstance>
  sealed inline-only slot lpstrfilter-value :: <lpcstr>
  sealed inline-only slot lpstrcustomfilter-value :: <lpstr>
  sealed inline-only slot nmaxcustfilter-value :: <dword>
  sealed inline-only slot nfilterindex-value :: <dword>
  sealed inline-only slot lpstrfile-value :: <lpstr>
  sealed inline-only slot nmaxfile-value :: <dword>
  sealed inline-only slot lpstrfiletitle-value :: <lpstr>
  sealed inline-only slot nmaxfiletitle-value :: <dword>
  sealed inline-only slot lpstrinitialdir-value :: <lpcstr>
  sealed inline-only slot lpstrtitle-value :: <lpcstr>
  sealed inline-only slot flags-value :: <dword>
  sealed inline-only slot nfileoffset-value :: <word>
  sealed inline-only slot nfileextension-value :: <word>
  sealed inline-only slot lpstrdefext-value :: <lpcstr>
  sealed inline-only slot lcustdata-value :: <lparam>
  sealed inline-only slot lpfnhook-value :: <c-function-pointer>
  sealed inline-only slot lptemplatename-value :: <lpcstr>
  :pack 1
  :pointer-type-name <lpopenfilename>
  :c-name "struct tagOFNA")
(define-domain make sealed singleton (<lpopenfilename>))
(define-domain initialize sealed <lpopenfilename>)

(define-c-struct <choosecolor>
  sealed inline-only slot lstructsize-value :: <dword>
  sealed inline-only slot hwndowner-value :: <hwnd>
  sealed inline-only slot hinstance-value :: <hwnd>
  sealed inline-only slot rgbresult-value :: <colorref>
  sealed inline-only slot lpcustcolors-value :: <lpcolorref>
  sealed inline-only slot flags-value :: <dword>
  sealed inline-only slot lcustdata-value :: <lparam>
  sealed inline-only slot lpfnhook-value :: <c-function-pointer>
  sealed inline-only slot lptemplatename-value :: <lpcstr>
  :pack 1
  :pointer-type-name <lpchoosecolor>
  :c-name "struct tagCHOOSECOLORA")
(define-domain make sealed singleton (<lpchoosecolor>))
(define-domain initialize sealed <lpchoosecolor>)

(define-c-struct <choosefont>
  sealed inline-only slot lstructsize-value :: <dword>
  sealed inline-only slot hwndowner-value :: <hwnd>
  sealed inline-only slot hdc-value :: <hdc>
  sealed inline-only slot lplogfont-value :: <lplogfont>
  sealed inline-only slot ipointsize-value :: <int>
  sealed inline-only slot flags-value :: <dword>
  sealed inline-only slot rgbcolors-value :: <colorref>
  sealed inline-only slot lcustdata-value :: <lparam>
  sealed inline-only slot lpfnhook-value :: <c-function-pointer>
  sealed inline-only slot lptemplatename-value :: <lpcstr>
  sealed inline-only slot hinstance-value :: <hinstance>
  sealed inline-only slot lpszstyle-value :: <lpstr>
  sealed inline-only slot nfonttype-value :: <word>
  sealed inline-only slot ___missing_alignment__ :: <word>
  sealed inline-only slot nsizemin-value :: <int>
  sealed inline-only slot nsizemax-value :: <int>
  :pack 1
  :pointer-type-name <lpchoosefont>
  :c-name "struct tagCHOOSEFONTA")
(define-domain make sealed singleton (<lpchoosefont>))
(define-domain initialize sealed <lpchoosefont>)

(define-c-struct <printdlg>
  sealed inline-only slot lstructsize-value :: <dword>
  sealed inline-only slot hwndowner-value :: <hwnd>
  sealed inline-only slot hdevmode-value :: <hglobal>
  sealed inline-only slot hdevnames-value :: <hglobal>
  sealed inline-only slot hdc-value :: <hdc>
  sealed inline-only slot flags-value :: <dword>
  sealed inline-only slot nfrompage-value :: <word>
  sealed inline-only slot ntopage-value :: <word>
  sealed inline-only slot nminpage-value :: <word>
  sealed inline-only slot nmaxpage-value :: <word>
  sealed inline-only slot ncopies-value :: <word>
  sealed inline-only slot hinstance-value :: <hinstance>
  sealed inline-only slot lcustdata-value :: <lparam>
  sealed inline-only slot lpfnprinthook-value :: <c-function-pointer>
  sealed inline-only slot lpfnsetuphook-value :: <c-function-pointer>
  sealed inline-only slot lpprinttemplatename-value :: <lpcstr>
  sealed inline-only slot lpsetuptemplatename-value :: <lpcstr>
  sealed inline-only slot hprinttemplate-value :: <hglobal>
  sealed inline-only slot hsetuptemplate-value :: <hglobal>
  :pack 1
  :pointer-type-name <lpprintdlg>
  :c-name "struct tagPDA")
(define-domain make sealed singleton (<lpprintdlg>))
(define-domain initialize sealed <lpprintdlg>)

(define-c-struct <toolinfoa>
  sealed inline-only slot cbsize-value :: <uint>
  sealed inline-only slot uflags-value :: <uint>
  sealed inline-only slot hwnd-value :: <hwnd>
  sealed inline-only slot uid-value :: <uint>
  sealed inline-only slot rect-value :: <rect>
  sealed inline-only slot hinst-value :: <hinstance>
  sealed inline-only slot lpsztext-value :: <lpstr>
  :pack 1
  :pointer-type-name <lptoolinfoa>
  :c-name "struct tagTOOLINFOA")
(define-domain make sealed singleton (<lptoolinfoa>))
(define-domain initialize sealed <lptoolinfoa>)

(define-c-struct <tooltiptexta>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot lpsztext-value :: <lpstr>
  sealed inline-only array slot sztext-array :: <c-char> , :length 80 ,
        :address-getter sztext-value
  sealed inline-only slot hinst-value :: <hinstance>
  sealed inline-only slot uflags-value :: <uint>
  :pack 1
  :pointer-type-name <lptooltiptext>
  :c-name "struct tagNMTTDISPIFNOA")
(define-domain make sealed singleton (<lptooltiptext>))
(define-domain initialize sealed <lptooltiptext>)

(define-c-struct <lv-itema>
  sealed inline-only slot mask-value :: <uint>
  sealed inline-only slot iitem-value :: <c-int>
  sealed inline-only slot isubitem-value :: <c-int>
  sealed inline-only slot state-value :: <uint>
  sealed inline-only slot statemask-value :: <uint>
  sealed inline-only slot psztext-value :: <lpstr>
  sealed inline-only slot cchtextmax-value :: <c-int>
  sealed inline-only slot iimage-value :: <c-int>
  sealed inline-only slot lparam-value :: <lparam>
  :pack 1
  :pointer-type-name <lplv-item>
  :c-name "struct tagLVITEMA")
(define-domain make sealed singleton (<lplv-item>))
(define-domain initialize sealed <lplv-item>)

(define-c-struct <lv-hittestinfo>
  sealed inline-only slot pt-value :: w/<point>
  sealed inline-only slot flags-value :: <uint>
  sealed inline-only slot iitem-value :: <c-int>
  :pack 1
  :pointer-type-name <lplv-hittestinfo>
  :c-name "struct tagLVHITTESTINFO")
(define-domain make sealed singleton (<lplv-hittestinfo>))
(define-domain initialize sealed <lplv-hittestinfo>)

(define-c-struct <lv-columna>
  sealed inline-only slot mask-value :: <uint>
  sealed inline-only slot fmt-value :: <c-int>
  sealed inline-only slot cx-value :: <c-int>
  sealed inline-only slot psztext-value :: <lpstr>
  sealed inline-only slot cchtextmax-value :: <c-int>
  sealed inline-only slot isubitem-value :: <c-int>
  :pack 1
  :pointer-type-name <lplv-column>
  :c-name "struct tagLVCOLUMNA")
(define-domain make sealed singleton (<lplv-column>))
(define-domain initialize sealed <lplv-column>)

(define-c-struct <nm-listview>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot iitem-value :: <c-int>
  sealed inline-only slot isubitem-value :: <c-int>
  sealed inline-only slot unewstate-value :: <uint>
  sealed inline-only slot uoldstate-value :: <uint>
  sealed inline-only slot uchanged-value :: <uint>
  sealed inline-only slot ptaction-value :: w/<point>
  sealed inline-only slot lparam-value :: <lparam>
  :pack 1
  :pointer-type-name <lpnm-listview>
  :c-name "struct tagNMLISTVIEW")
(define-domain make sealed singleton (<lpnm-listview>))
(define-domain initialize sealed <lpnm-listview>)

(define-c-struct <lv-keydown>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot wvkey-value :: <word>
  sealed inline-only slot flags-value :: <uint>
  :pack 1
  :pointer-type-name <lplv-keydown>
  :c-name "struct tagLVKEYDOWN")
(define-domain make sealed singleton (<lplv-keydown>))
(define-domain initialize sealed <lplv-keydown>)

(define-c-struct <tv-itema>
  sealed inline-only slot mask-value :: <uint>
  sealed inline-only slot hitem-value :: <htreeitem>
  sealed inline-only slot state-value :: <uint>
  sealed inline-only slot statemask-value :: <uint>
  sealed inline-only slot psztext-value :: <lpstr>
  sealed inline-only slot cchtextmax-value :: <c-int>
  sealed inline-only slot iimage-value :: <c-int>
  sealed inline-only slot iselectedimage-value :: <c-int>
  sealed inline-only slot cchildren-value :: <c-int>
  sealed inline-only slot lparam-value :: <lparam>
  :pack 1
  :pointer-type-name <lptvitem>
  :c-name "struct tagTVITEMA")
(define-domain make sealed singleton (<lptvitem>))
(define-domain initialize sealed <lptvitem>)
(defconstant <tvitema> <tv-itema> (declare (dylan-modifiers inline)))
(defconstant <lptv-item> <lptvitem> (declare (dylan-modifiers inline)))


(define-c-struct <tv-insertstructa>
  sealed inline-only slot hparent-value :: <htreeitem>
  sealed inline-only slot hinsertafter-value :: <htreeitem>
  sealed inline-only slot item-value :: <tv-itema>
  :pack 1
  :pointer-type-name <lptv-insertstruct>
  :c-name "struct tagTVINSERTSTRUCTA")
(define-domain make sealed singleton (<lptv-insertstruct>))
(define-domain initialize sealed <lptv-insertstruct>)

(define-c-struct <tv-hittestinfo>
  sealed inline-only slot pt-value :: w/<point>
  sealed inline-only slot flags-value :: <uint>
  sealed inline-only slot hitem-value :: <htreeitem>
  :pack 1
  :pointer-type-name <lptv-hittestinfo>
  :c-name "struct tagTVHITTESTINFO")
(define-domain make sealed singleton (<lptv-hittestinfo>))
(define-domain initialize sealed <lptv-hittestinfo>)

(define-c-struct <nm-treeviewa>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot action-value :: <uint>
  sealed inline-only slot itemold-value :: <tvitema>
  sealed inline-only slot itemnew-value :: <tvitema>
  sealed inline-only slot ptdrag-value :: w/<point>
  :pack 1
  :pointer-type-name <lpnm-treeview>
  :c-name "struct tagNMTREEVIEWA")
(define-domain make sealed singleton (<lpnm-treeviewa>))
(define-domain initialize sealed <lpnm-treeviewa>)
(defconstant <lpnm-treeviewa> <lpnm-treeview> (declare (dylan-modifiers inline)))

(define-c-struct <tv-keydown>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot wvkey-value :: <word>
  sealed inline-only slot flags-value :: <uint>
  :pack 1
  :pointer-type-name <lptv-keydown>
  :c-name "struct tagTVKEYDOWN")
(define-domain make sealed singleton (<lptv-keydown>))
(define-domain initialize sealed <lptv-keydown>)

(define-c-struct <tc-itema>
  sealed inline-only slot mask-value :: <uint>
  sealed inline-only slot lpreserved1 :: <uint>
  sealed inline-only slot lpreserved2 :: <uint>
  sealed inline-only slot psztext-value :: <lpstr>
  sealed inline-only slot cchtextmax-value :: <c-int>
  sealed inline-only slot iimage-value :: <c-int>
  sealed inline-only slot lparam-value :: <lparam>
  :pack 1
  :pointer-type-name <lptc-itema>
  :c-name "struct tagTCITEMA")
(define-domain make sealed singleton (<lptc-itema>))
(define-domain initialize sealed <lptc-itema>)

(define-c-struct <tc-keydown>
  sealed inline-only slot hdr-value :: <nmhdr>
  sealed inline-only slot wvkey-value :: <word>
  sealed inline-only slot flags-value :: <uint>
  :pack 1
  :pointer-type-name <lptc-keydown>
  :c-name "struct tagTCKEYDOWN")
(define-domain make sealed singleton (<lptc-keydown>))
(define-domain initialize sealed <lptc-keydown>)

(define-c-struct <hh-aklink>
  sealed inline-only slot cbstruct-value :: <c-int>
  sealed inline-only slot freserved :: <bool>
  sealed inline-only slot pszkeywords-value :: <lpctstr>
  sealed inline-only slot pszurl-value :: <lpctstr>
  sealed inline-only slot pszmsgtext-value :: <lpctstr>
  sealed inline-only slot pszmsgtitle-value :: <lpctstr>
  sealed inline-only slot pszwindow-value :: <lpctstr>
  sealed inline-only slot findexonfail-value :: <bool>
  :pointer-type-name <lphh-aklink>
  :c-name "struct tagHH_AKLINK")
(define-domain make sealed singleton (<lphh-aklink>))
(define-domain initialize sealed <lphh-aklink>)

(define-c-struct <actctx>
  sealed inline-only slot cbsize-value :: <dword>
  sealed inline-only slot dwflags-value :: <dword>
  sealed inline-only slot lpsource-value :: <lpcstr>
  sealed inline-only slot wprocessorarchitecture-value :: <ushort>
  sealed inline-only slot wlangid-value :: <word>
  sealed inline-only slot lpassemblydirectory-value :: <lpcstr>
  sealed inline-only slot lpresourcename-value :: <lpcstr>
  sealed inline-only slot lpapplicationname-value :: <lpcstr>
  sealed inline-only slot hmodule-value :: <hmodule>
  :pointer-type-name <pactctx>
  :c-name "struct tagACTCTXA")
(define-domain make sealed singleton (<pactctx>))
(define-domain initialize sealed <pactctx>)
(defconstant <pcactctx> #| const |# <pactctx> (declare (dylan-modifiers inline)))

(define-macro callback-definer
  (dylan-brace define callback ? new:name :: ? (equal ftype:name ?) old:name) =>
        (dylan-brace ? ftype ## (funcall "-callback-wrapper" ? new ? old)))

(define-macro <wndproc>-callback-wrapper
  (dylan-brace (<wndproc>-callback-wrapper ? new:name ? old:name)) =>
    (dylan-brace define c-callable-wrapper ? new of ? old
        parameter hwnd :: <hwnd>
        parameter msg :: <uint>
        parameter wparam :: <wparam>
        parameter lparam :: <lparam>
        result value :: <lresult>
        :c-modifiers "__stdcall"
      end c-callable-wrapper))

(define-macro <dlgproc>-callback-wrapper
  (dylan-brace (<dlgproc>-callback-wrapper ? new:name ? old:name)) =>
    (dylan-brace define c-callable-wrapper ? new of ? old
        parameter hwnd :: <hwnd>
        parameter msg :: <uint>
        parameter wparam :: <wparam>
        parameter lparam :: <lparam>
        result value :: <bool>
        :c-modifiers "__stdcall"
      end c-callable-wrapper))

(define-macro <enumrestypeproc>-callback-wrapper
 (dylan-brace (<enumrestypeproc>-callback-wrapper ? new:name ? old:name)) =>
 (dylan-brace define c-callable-wrapper ? new of ? old
  parameter hmodule :: <hmodule>
  parameter lptype :: <lptstr>
  parameter lparam :: <long>
  result value :: <bool>
  :c-modifiers "__stdcall"
 end c-callable-wrapper))

(define-macro <enumresnameproc>-callback-wrapper
 (dylan-brace (<enumresnameproc>-callback-wrapper ? new:name ? old:name)) =>
 (dylan-brace define c-callable-wrapper ? new of ? old
  parameter hmodule :: <hmodule>
  parameter lptype :: <lpctstr>
  parameter lpname :: <lptstr>
  parameter lparam :: <long>
  result value :: <bool>
  :c-modifiers "__stdcall"
 end c-callable-wrapper))

(define-macro <enumreslangproc>-callback-wrapper
 (dylan-brace (<enumreslangproc>-callback-wrapper ? new:name ? old:name)) =>
 (dylan-brace define c-callable-wrapper ? new of ? old
  parameter hmodule :: <hmodule>
  parameter lptype :: <lpctstr>
  parameter lpname :: <lpctstr>
  parameter wlanguage :: <word>
  parameter lparam :: <long>
  result value :: <bool>
  :c-modifiers "__stdcall"
 end c-callable-wrapper))


(define-c-function arc inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter int6 :: <c-int>
  parameter int7 :: <c-int>
  parameter int8 :: <c-int>
  parameter int9 :: <c-int>
  result value :: <bool>
  :c-name "Arc" , :c-modifiers "__stdcall")

(define-c-function bitblt inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter hdc6 :: <hdc>
  parameter int7 :: <c-int>
  parameter int8 :: <c-int>
  parameter dword9 :: <dword>
  result value :: <bool>
  :c-name "BitBlt" , :c-modifiers "__stdcall")

(define-c-function createcompatiblebitmap inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  result value :: <hbitmap>
  :c-name "CreateCompatibleBitmap" , :c-modifiers "__stdcall")

(define-c-function createcompatibledc inline-only
  parameter hdc1 :: <hdc>
  result value :: <hdc>
  :c-name "CreateCompatibleDC" , :c-modifiers "__stdcall")

(define-c-function createfont inline-only
  parameter int1 :: <c-int>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter dword6 :: <dword>
  parameter dword7 :: <dword>
  parameter dword8 :: <dword>
  parameter dword9 :: <dword>
  parameter dword10 :: <dword>
  parameter dword11 :: <dword>
  parameter dword12 :: <dword>
  parameter dword13 :: <dword>
  parameter lpcstr14 :: <lpcstr>
  result value :: <hfont>
  :c-name "CreateFontA" , :c-modifiers "__stdcall")

(define-c-function createpen inline-only
  parameter int1 :: <c-int>
  parameter int2 :: <c-int>
  parameter colorref3 :: <colorref>
  result value :: <hpen>
  :c-name "CreatePen" , :c-modifiers "__stdcall")

(define-c-function createpatternbrush inline-only
  parameter hbitmap1 :: <hbitmap>
  result value :: <hbrush>
  :c-name "CreatePatternBrush" , :c-modifiers "__stdcall")

(define-c-function createsolidbrush inline-only
  parameter colorref1 :: <colorref>
  result value :: <hbrush>
  :c-name "CreateSolidBrush" , :c-modifiers "__stdcall")

(define-c-function deletedc inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "DeleteDC" , :c-modifiers "__stdcall")

(define-c-function deleteobject inline-only
  parameter hgdiobj1 :: <hgdiobj>
  result value :: <bool>
  :c-name "DeleteObject" , :c-modifiers "__stdcall")

(define-c-function ellipse inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  result value :: <bool>
  :c-name "Ellipse" , :c-modifiers "__stdcall")

(define-c-function getdevicecaps inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  result value :: <c-int>
  :c-name "GetDeviceCaps" , :c-modifiers "__stdcall")

(define-c-function getstockobject inline-only
  parameter int1 :: <c-int>
  result value :: <hgdiobj>
  :c-name "GetStockObject" , :c-modifiers "__stdcall")

(define-c-function gettextextentpoint32 inline-only
  parameter hdc1 :: <hdc>
  parameter lpcstr2 :: <lpcstr>
  parameter int3 :: <c-int>
  parameter lpsize4 :: <lpsize>
  result value :: <bool>
  :c-name "GetTextExtentPoint32A" , :c-modifiers "__stdcall")

(define-c-function lineto inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  result value :: <bool>
  :c-name "LineTo" , :c-modifiers "__stdcall")

(define-c-function pie inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter int6 :: <c-int>
  parameter int7 :: <c-int>
  parameter int8 :: <c-int>
  parameter int9 :: <c-int>
  result value :: <bool>
  :c-name "Pie" , :c-modifiers "__stdcall")

(define-c-function rectangle inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  result value :: <bool>
  :c-name "Rectangle" , :c-modifiers "__stdcall")

(define-c-function roundrect inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter int6 :: <c-int>
  parameter int7 :: <c-int>
  result value :: <bool>
  :c-name "RoundRect" , :c-modifiers "__stdcall")

(define-c-function selectobject inline-only
  parameter hdc1 :: <hdc>
  parameter hgdiobj2 :: <hgdiobj>
  result value :: <hgdiobj>
  :c-name "SelectObject" , :c-modifiers "__stdcall")

(define-c-function setbkcolor inline-only
  parameter hdc1 :: <hdc>
  parameter colorref2 :: <colorref>
  result value :: <colorref>
  :c-name "SetBkColor" , :c-modifiers "__stdcall")

(define-c-function setbkmode inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  result value :: <c-int>
  :c-name "SetBkMode" , :c-modifiers "__stdcall")

(define-c-function setpixel inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter colorref4 :: <colorref>
  result value :: <colorref>
  :c-name "SetPixel" , :c-modifiers "__stdcall")

(define-c-function setrop2 inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  result value :: <c-int>
  :c-name "SetROP2" , :c-modifiers "__stdcall")

(define-c-function settextcolor inline-only
  parameter hdc1 :: <hdc>
  parameter colorref2 :: <colorref>
  result value :: <colorref>
  :c-name "SetTextColor" , :c-modifiers "__stdcall")

(define-c-function settextalign inline-only
  parameter hdc1 :: <hdc>
  parameter uint2 :: <uint>
  result value :: <uint>
  :c-name "SetTextAlign" , :c-modifiers "__stdcall")

(define-c-function gettextmetrics inline-only
  parameter hdc1 :: <hdc>
  parameter lptextmetrica2 :: <lptextmetric>
  result value :: <bool>
  :c-name "GetTextMetricsA" , :c-modifiers "__stdcall")

(define-c-function abortpath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "AbortPath" , :c-modifiers "__stdcall")

(define-c-function arcto inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter int6 :: <c-int>
  parameter int7 :: <c-int>
  parameter int8 :: <c-int>
  parameter int9 :: <c-int>
  result value :: <bool>
  :c-name "ArcTo" , :c-modifiers "__stdcall")

(define-c-function beginpath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "BeginPath" , :c-modifiers "__stdcall")

(define-c-function closefigure inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "CloseFigure" , :c-modifiers "__stdcall")

(define-c-function endpath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "EndPath" , :c-modifiers "__stdcall")

(define-c-function fillpath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "FillPath" , :c-modifiers "__stdcall")

(define-c-function selectclippath inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  result value :: <bool>
  :c-name "SelectClipPath" , :c-modifiers "__stdcall")

(define-c-function strokeandfillpath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "StrokeAndFillPath" , :c-modifiers "__stdcall")

(define-c-function strokepath inline-only
  parameter hdc1 :: <hdc>
  result value :: <bool>
  :c-name "StrokePath" , :c-modifiers "__stdcall")

(define-c-function getobject inline-only
  parameter hgdiobj1 :: <hgdiobj>
  parameter int2 :: <c-int>
  parameter lpvoid3 :: <lpvoid>
  result value :: <c-int>
  :c-name "GetObjectA" , :c-modifiers "__stdcall")

(define-c-function movetoex inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter lppoint4 :: <lppoint>
  result value :: <bool>
  :c-name "MoveToEx" , :c-modifiers "__stdcall")

(define-c-function textout inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter int3 :: <c-int>
  parameter lpcstr4 :: <lpcstr>
  parameter int5 :: <c-int>
  result value :: <bool>
  :c-name "TextOutA" , :c-modifiers "__stdcall")

(define-c-function polygon inline-only
  parameter hdc1 :: <hdc>
  parameter lppoint2 ::  #| const |# <lppoint>
  parameter int3 :: <c-int>
  result value :: <bool>
  :c-name "Polygon" , :c-modifiers "__stdcall")

(define-c-function polyline inline-only
  parameter hdc1 :: <hdc>
  parameter lppoint2 ::  #| const |# <lppoint>
  parameter int3 :: <c-int>
  result value :: <bool>
  :c-name "Polyline" , :c-modifiers "__stdcall")

(define-c-function polybezierto inline-only
  parameter hdc1 :: <hdc>
  parameter lppoint2 ::  #| const |# <lppoint>
  parameter dword3 :: <dword>
  result value :: <bool>
  :c-name "PolyBezierTo" , :c-modifiers "__stdcall")

(define-c-function gettextface inline-only
  parameter hdc1 :: <hdc>
  parameter int2 :: <c-int>
  parameter lpstr3 :: <lpstr>
  result value :: <c-int>
  :c-name "GetTextFaceA" , :c-modifiers "__stdcall")

(define-c-function globalalloc inline-only
  parameter uflags :: <uint>
  parameter dwbytes :: <dword>
  result value :: <hglobal>
  :c-name "GlobalAlloc" , :c-modifiers "__stdcall")

(define-c-function globallock inline-only
  parameter hmem :: <hglobal>
  result value :: <lpvoid>
  :c-name "GlobalLock" , :c-modifiers "__stdcall")

(define-c-function globalunlock inline-only
  parameter hmem :: <hglobal>
  result value :: <bool>
  :c-name "GlobalUnlock" , :c-modifiers "__stdcall")

(define-c-function exitprocess inline-only
  parameter uexitcode :: <uint>
  :c-name "ExitProcess" , :c-modifiers "__stdcall")

(define-c-function getlasterror inline-only
  result value :: <dword>
  :c-name "GetLastError" , :c-modifiers "__stdcall")

(define-c-function setlasterror inline-only
  parameter dwerrcode :: <dword>
  :c-name "SetLastError" , :c-modifiers "__stdcall")

(define-c-function getmodulefilename inline-only
  parameter hmodule :: <hmodule>
  parameter lpfilename :: <lpstr>
  parameter nsize :: <dword>
  result value :: <dword>
  :c-name "GetModuleFileNameA" , :c-modifiers "__stdcall")

(define-c-function getmodulehandle inline-only
  parameter lpmodulename :: <lpcstr>
  result value :: <hmodule>
  :c-name "GetModuleHandleA" , :c-modifiers "__stdcall")

(define-c-function getprocaddress inline-only
  parameter hmodule :: <hmodule>
  parameter lpprocname :: <lpcstr>
  result value :: <c-function-pointer>
  :c-name "GetProcAddress" , :c-modifiers "__stdcall")

(define-c-function getstartupinfo inline-only
  parameter lpstartupinfo :: <lpstartupinfo>
  :c-name "GetStartupInfoA" , :c-modifiers "__stdcall")

(define-c-function outputdebugstring inline-only
  parameter lpoutputstring :: <lpcstr>
  :c-name "OutputDebugStringA" , :c-modifiers "__stdcall")

(define-c-function getversionex inline-only
  parameter lpversioninformation :: <lposversioninfo>
  result value :: <bool>
  :c-name "GetVersionExA" , :c-modifiers "__stdcall")

(define-c-function isdbcsleadbyte inline-only
  parameter testchar :: <c-byte>
  result value :: <bool>
  :c-name "IsDBCSLeadByte" , :c-modifiers "__stdcall")

(define-c-function drawedge inline-only
  parameter hdc :: <hdc>
  parameter qrc :: <lprect>
  parameter edge :: <uint>
  parameter grfflags :: <uint>
  result value :: <bool>
  :c-name "DrawEdge" , :c-modifiers "__stdcall")

(define-c-function getmessage inline-only
  parameter lpmsg :: <lpmsg>
  parameter hwnd :: <hwnd>
  parameter wmsgfiltermin :: <uint>
  parameter wmsgfiltermax :: <uint>
  result value :: <bool>
  :c-name "GetMessageA" , :c-modifiers "__stdcall")

(define-c-function translatemessage inline-only
  parameter lpmsg ::  #| const |# <lpmsg>
  result value :: <bool>
  :c-name "TranslateMessage" , :c-modifiers "__stdcall")

(define-c-function dispatchmessage inline-only
  parameter lpmsg ::  #| const |# <lpmsg>
  result value :: <long>
  :c-name "DispatchMessageA" , :c-modifiers "__stdcall")

(define-c-function sendmessage inline-only
  parameter hwnd :: <hwnd>
  parameter msg :: <uint>
  parameter wparam :: <wparam>
  parameter lparam :: <lparam>
  result value :: <lresult>
  :c-name "SendMessageA" , :c-modifiers "__stdcall")

(define-c-function postmessage inline-only
  parameter hwnd :: <hwnd>
  parameter msg :: <uint>
  parameter wparam :: <wparam>
  parameter lparam :: <lparam>
  result value :: <bool>
  :c-name "PostMessageA" , :c-modifiers "__stdcall")

(define-c-function defwindowproc inline-only
  parameter hwnd :: <hwnd>
  parameter msg :: <uint>
  parameter wparam :: <wparam>
  parameter lparam :: <lparam>
  result value :: <lresult>
  :c-name "DefWindowProcA" , :c-modifiers "__stdcall")

(define-c-function postquitmessage inline-only
  parameter nexitcode :: <c-int>
  :c-name "PostQuitMessage" , :c-modifiers "__stdcall")

(define-c-function callwindowproc inline-only
  parameter lpprevwndfunc :: <c-function-pointer>
  parameter hwnd :: <hwnd>
  parameter msg :: <uint>
  parameter wparam :: <wparam>
  parameter lparam :: <lparam>
  result value :: <lresult>
  :c-name "CallWindowProcA" , :c-modifiers "__stdcall")

(define-c-function registerclass inline-only
  parameter lpwndclass ::  #| const |# <lpwndclassa>
  result value :: <atom>
  :c-name "RegisterClassA" , :c-modifiers "__stdcall")

(define-c-function unregisterclass inline-only
  parameter lpclassname :: <lpcstr>
  parameter hinstance :: <hinstance>
  result value :: <bool>
  :c-name "UnregisterClassA" , :c-modifiers "__stdcall")

(define-c-function destroywindow inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "DestroyWindow" , :c-modifiers "__stdcall")

(define-c-function showwindow inline-only
  parameter hwnd :: <hwnd>
  parameter ncmdshow :: <c-int>
  result value :: <bool>
  :c-name "ShowWindow" , :c-modifiers "__stdcall")

(define-c-function setwindowpos inline-only
  parameter hwnd :: <hwnd>
  parameter hwndinsertafter :: <hwnd>
  parameter x :: <c-int>
  parameter y :: <c-int>
  parameter cx :: <c-int>
  parameter cy :: <c-int>
  parameter uflags :: <uint>
  result value :: <bool>
  :c-name "SetWindowPos" , :c-modifiers "__stdcall")

(define-c-function iswindowvisible inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "IsWindowVisible" , :c-modifiers "__stdcall")

(define-c-function getdlgitem inline-only
  parameter hdlg :: <hwnd>
  parameter niddlgitem :: <c-int>
  result value :: <hwnd>
  :c-name "GetDlgItem" , :c-modifiers "__stdcall")

(define-c-function getdialogbaseunits inline-only
  result value :: <c-both-long>
  :c-name "GetDialogBaseUnits" , :c-modifiers "__stdcall")


(define-c-function defdlgproc inline-only
  parameter hdlg :: <hwnd>
  parameter msg :: <uint>
  parameter wparam :: <wparam>
  parameter lparam :: <lparam>
  result value :: <lresult>
  :c-name "DefDlgProcA" , :c-modifiers "__stdcall")

(define-c-function openclipboard inline-only
  parameter hwndnewowner :: <hwnd>
  result value :: <bool>
  :c-name "OpenClipboard" , :c-modifiers "__stdcall")

(define-c-function closeclipboard inline-only
  result value :: <bool>
  :c-name "CloseClipboard" , :c-modifiers "__stdcall")

(define-c-function getclipboardowner inline-only
  result value :: <hwnd>
  :c-name "GetClipboardOwner" , :c-modifiers "__stdcall")

(define-c-function setclipboarddata inline-only
  parameter uformat :: <uint>
  parameter hmem :: <handle>
  result value :: <handle>
  :c-name "SetClipboardData" , :c-modifiers "__stdcall")

(define-c-function getclipboarddata inline-only
  parameter uformat :: <uint>
  result value :: <handle>
  :c-name "GetClipboardData" , :c-modifiers "__stdcall")

(define-c-function enumclipboardformats inline-only
  parameter format :: <uint>
  result value :: <uint>
  :c-name "EnumClipboardFormats" , :c-modifiers "__stdcall")

(define-c-function emptyclipboard inline-only
  result value :: <bool>
  :c-name "EmptyClipboard" , :c-modifiers "__stdcall")

(define-c-function setfocus inline-only
  parameter hwnd :: <hwnd>
  result value :: <hwnd>
  :c-name "SetFocus" , :c-modifiers "__stdcall")

(define-c-function getfocus inline-only
  result value :: <hwnd>
  :c-name "GetFocus" , :c-modifiers "__stdcall")

(define-c-function getkeystate inline-only
  parameter nvirtkey :: <c-int>
  result value :: <short>
  :c-name "GetKeyState" , :c-modifiers "__stdcall")

(define-c-function toascii inline-only
  parameter uvirtkey :: <uint>
  parameter uscancode :: <uint>
  parameter lpkeystate :: <pbyte>
  parameter lpchar :: <lpword>
  parameter uflags :: <uint>
  result value :: <c-int>
  :c-name "ToAscii" , :c-modifiers "__stdcall")

(define-c-function tounicode inline-only
  parameter wvirtkey :: <uint>
  parameter wscancode :: <uint>
  parameter lpkeystate :: <pbyte>
  parameter pwszbuff :: <lpwstr>
  parameter cchbuff :: <c-int>
  parameter wflags :: <uint>
  result value :: <c-int>
  :c-name "ToUnicode" , :c-modifiers "__stdcall")

(define-c-function setcapture inline-only
  parameter hwnd :: <hwnd>
  result value :: <hwnd>
  :c-name "SetCapture" , :c-modifiers "__stdcall")

(define-c-function releasecapture inline-only
  result value :: <bool>
  :c-name "ReleaseCapture" , :c-modifiers "__stdcall")

(define-c-function settimer inline-only
  parameter hwnd :: <hwnd>
  parameter nidevent :: <uint>
  parameter uelapse :: <uint>
  parameter lptimerfunc :: <c-function-pointer>
  result value :: <uint>
  :c-name "SetTimer" , :c-modifiers "__stdcall")

(define-c-function killtimer inline-only
  parameter hwnd :: <hwnd>
  parameter uidevent :: <uint>
  result value :: <bool>
  :c-name "KillTimer" , :c-modifiers "__stdcall")

(define-c-function enablewindow inline-only
  parameter hwnd :: <hwnd>
  parameter benable :: <bool>
  result value :: <bool>
  :c-name "EnableWindow" , :c-modifiers "__stdcall")

(define-c-function iswindowenabled inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "IsWindowEnabled" , :c-modifiers "__stdcall")

(define-c-function createacceleratortable inline-only
  parameter lpaccel1 :: <lpaccel>
  parameter int2 :: <c-int>
  result value :: <haccel>
  :c-name "CreateAcceleratorTableA" , :c-modifiers "__stdcall")

(define-c-function destroyacceleratortable inline-only
  parameter haccel :: <haccel>
  result value :: <bool>
  :c-name "DestroyAcceleratorTable" , :c-modifiers "__stdcall")

(define-c-function translateaccelerator inline-only
  parameter hwnd :: <hwnd>
  parameter hacctable :: <haccel>
  parameter lpmsg :: <lpmsg>
  result value :: <c-int>
  :c-name "TranslateAcceleratorA" , :c-modifiers "__stdcall")

(define-c-function getsystemmetrics inline-only
  parameter nindex :: <c-int>
  result value :: <c-int>
  :c-name "GetSystemMetrics" , :c-modifiers "__stdcall")

(define-c-function getmenu inline-only
  parameter hwnd :: <hwnd>
  result value :: <hmenu>
  :c-name "GetMenu" , :c-modifiers "__stdcall")

(define-c-function setmenu inline-only
  parameter hwnd :: <hwnd>
  parameter hmenu :: <hmenu>
  result value :: <bool>
  :c-name "SetMenu" , :c-modifiers "__stdcall")

(define-c-function drawmenubar inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "DrawMenuBar" , :c-modifiers "__stdcall")

(define-c-function createmenu inline-only
  result value :: <hmenu>
  :c-name "CreateMenu" , :c-modifiers "__stdcall")

(define-c-function createpopupmenu inline-only
  result value :: <hmenu>
  :c-name "CreatePopupMenu" , :c-modifiers "__stdcall")

(define-c-function destroymenu inline-only
  parameter hmenu :: <hmenu>
  result value :: <bool>
  :c-name "DestroyMenu" , :c-modifiers "__stdcall")

(define-c-function checkmenuitem inline-only
  parameter hmenu :: <hmenu>
  parameter uidcheckitem :: <uint>
  parameter ucheck :: <uint>
  result value :: <dword>
  :c-name "CheckMenuItem" , :c-modifiers "__stdcall")

(define-c-function enablemenuitem inline-only
  parameter hmenu :: <hmenu>
  parameter uidenableitem :: <uint>
  parameter uenable :: <uint>
  result value :: <bool>
  :c-name "EnableMenuItem" , :c-modifiers "__stdcall")

(define-c-function getsubmenu inline-only
  parameter hmenu :: <hmenu>
  parameter npos :: <c-int>
  result value :: <hmenu>
  :c-name "GetSubMenu" , :c-modifiers "__stdcall")

(define-c-function getmenuitemcount inline-only
  parameter hmenu :: <hmenu>
  result value :: <c-int>
  :c-name "GetMenuItemCount" , :c-modifiers "__stdcall")

(define-c-function appendmenu inline-only
  parameter hmenu :: <hmenu>
  parameter uflags :: <uint>
  parameter uidnewitem :: <uint>
  parameter lpnewitem :: <lpcstr>
  result value :: <bool>
  :c-name "AppendMenuA" , :c-modifiers "__stdcall")

(define-c-function deletemenu inline-only
  parameter hmenu :: <hmenu>
  parameter uposition :: <uint>
  parameter uflags :: <uint>
  result value :: <bool>
  :c-name "DeleteMenu" , :c-modifiers "__stdcall")

(define-c-function insertmenuitem inline-only
  parameter hmenu1 :: <hmenu>
  parameter uint2 :: <uint>
  parameter bool3 :: <bool>
  parameter lpcmenuiteminfoa4 :: <lpmenuiteminfo>
  result value :: <bool>
  :c-name "InsertMenuItemA" , :c-modifiers "__stdcall")

(define-c-function setmenuiteminfo inline-only
  parameter hmenu1 :: <hmenu>
  parameter uint2 :: <uint>
  parameter bool3 :: <bool>
  parameter lpcmenuiteminfoa4 :: <lpmenuiteminfo>
  result value :: <bool>
  :c-name "SetMenuItemInfoA" , :c-modifiers "__stdcall")

(define-c-function tabbedtextout inline-only
  parameter hdc :: <hdc>
  parameter x :: <c-int>
  parameter y :: <c-int>
  parameter lpstring :: <lpcstr>
  parameter ncount :: <c-int>
  parameter ntabpositions :: <c-int>
  parameter lpntabstoppositions :: <lpint>
  parameter ntaborigin :: <c-int>
  result value :: <long>
  :c-name "TabbedTextOutA" , :c-modifiers "__stdcall")

(define-c-function gettabbedtextextent inline-only
  parameter hdc :: <hdc>
  parameter lpstring :: <lpcstr>
  parameter ncount :: <c-int>
  parameter ntabpositions :: <c-int>
  parameter lpntabstoppositions :: <lpint>
  result value :: <dword>
  :c-name "GetTabbedTextExtentA" , :c-modifiers "__stdcall")

(define-c-function updatewindow inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "UpdateWindow" , :c-modifiers "__stdcall")

(define-c-function getforegroundwindow inline-only
  result value :: <hwnd>
  :c-name "GetForegroundWindow" , :c-modifiers "__stdcall")

(define-c-function setforegroundwindow inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "SetForegroundWindow" , :c-modifiers "__stdcall")

(define-c-function getdc inline-only
  parameter hwnd :: <hwnd>
  result value :: <hdc>
  :c-name "GetDC" , :c-modifiers "__stdcall")

(define-c-function releasedc inline-only
  parameter hwnd :: <hwnd>
  parameter hdc :: <hdc>
  result value :: <c-int>
  :c-name "ReleaseDC" , :c-modifiers "__stdcall")

(define-c-function beginpaint inline-only
  parameter hwnd :: <hwnd>
  parameter lppaint :: <lppaintstruct>
  result value :: <hdc>
  :c-name "BeginPaint" , :c-modifiers "__stdcall")

(define-c-function endpaint inline-only
  parameter hwnd :: <hwnd>
  parameter lppaint ::  #| const |# <lppaintstruct>
  result value :: <bool>
  :c-name "EndPaint" , :c-modifiers "__stdcall")

(define-c-function invalidaterect inline-only
  parameter hwnd :: <hwnd>
  parameter lprect ::  #| const |# <lprect>
  parameter berase :: <bool>
  result value :: <bool>
  :c-name "InvalidateRect" , :c-modifiers "__stdcall")

(define-c-function setwindowtext inline-only
  parameter hwnd :: <hwnd>
  parameter lpstring :: <lpcstr>
  result value :: <bool>
  :c-name "SetWindowTextA" , :c-modifiers "__stdcall")

(define-c-function getwindowtext inline-only
  parameter hwnd :: <hwnd>
  parameter lpstring :: <lpstr>
  parameter nmaxcount :: <c-int>
  result value :: <c-int>
  :c-name "GetWindowTextA" , :c-modifiers "__stdcall")

(define-c-function getclientrect inline-only
  parameter hwnd :: <hwnd>
  parameter lprect :: <lprect>
  result value :: <bool>
  :c-name "GetClientRect" , :c-modifiers "__stdcall")

(define-c-function getwindowrect inline-only
  parameter hwnd :: <hwnd>
  parameter lprect :: <lprect>
  result value :: <bool>
  :c-name "GetWindowRect" , :c-modifiers "__stdcall")

(define-c-function adjustwindowrectex inline-only
  parameter lprect :: <lprect>
  parameter dwstyle :: <dword>
  parameter bmenu :: <bool>
  parameter dwexstyle :: <dword>
  result value :: <bool>
  :c-name "AdjustWindowRectEx" , :c-modifiers "__stdcall")

(define-c-function messagebox inline-only
  parameter hwnd :: <hwnd>
  parameter lptext :: <lpcstr>
  parameter lpcaption :: <lpcstr>
  parameter utype :: <uint>
  result value :: <c-int>
  :c-name "MessageBoxA" , :c-modifiers "__stdcall")

(define-c-function messagebeep inline-only
  parameter utype :: <uint>
  result value :: <bool>
  :c-name "MessageBeep" , :c-modifiers "__stdcall")

(define-c-function showcursor inline-only
  parameter bshow :: <bool>
  result value :: <c-int>
  :c-name "ShowCursor" , :c-modifiers "__stdcall")

(define-c-function setcursorpos inline-only
  parameter x :: <c-int>
  parameter y :: <c-int>
  result value :: <bool>
  :c-name "SetCursorPos" , :c-modifiers "__stdcall")

(define-c-function setcursor inline-only
  parameter hcursor :: <hcursor>
  result value :: <hcursor>
  :c-name "SetCursor" , :c-modifiers "__stdcall")

(define-c-function getcursorpos inline-only
  parameter lppoint :: <lppoint>
  result value :: <bool>
  :c-name "GetCursorPos" , :c-modifiers "__stdcall")

(define-c-function createcaret inline-only
  parameter hwnd :: <hwnd>
  parameter hbitmap :: <hbitmap>
  parameter nwidth :: <c-int>
  parameter nheight :: <c-int>
  result value :: <bool>
  :c-name "CreateCaret" , :c-modifiers "__stdcall")

(define-c-function destroycaret inline-only
  result value :: <bool>
  :c-name "DestroyCaret" , :c-modifiers "__stdcall")

(define-c-function hidecaret inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "HideCaret" , :c-modifiers "__stdcall")

(define-c-function showcaret inline-only
  parameter hwnd :: <hwnd>
  result value :: <bool>
  :c-name "ShowCaret" , :c-modifiers "__stdcall")

(define-c-function setcaretpos inline-only
  parameter x :: <c-int>
  parameter y :: <c-int>
  result value :: <bool>
  :c-name "SetCaretPos" , :c-modifiers "__stdcall")

(define-c-function clienttoscreen inline-only
  parameter hwnd :: <hwnd>
  parameter lppoint :: <lppoint>
  result value :: <bool>
  :c-name "ClientToScreen" , :c-modifiers "__stdcall")

(define-c-function screentoclient inline-only
  parameter hwnd :: <hwnd>
  parameter lppoint :: <lppoint>
  result value :: <bool>
  :c-name "ScreenToClient" , :c-modifiers "__stdcall")

(define-c-function getsyscolor inline-only
  parameter nindex :: <c-int>
  result value :: <dword>
  :c-name "GetSysColor" , :c-modifiers "__stdcall")

(define-c-function getwindowlong inline-only
  parameter hwnd :: <hwnd>
  parameter nindex :: <c-int>
  result value :: <long>
  :c-name "GetWindowLongA" , :c-modifiers "__stdcall")

(define-c-function setwindowlong inline-only
  parameter hwnd :: <hwnd>
  parameter nindex :: <c-int>
  parameter dwnewlong :: <c-both-long>
  result value :: <long>
  :c-name "SetWindowLongA" , :c-modifiers "__stdcall")

(define-c-function getclasslong inline-only
  parameter hwnd :: <hwnd>
  parameter nindex :: <c-int>
  result value :: <dword>
  :c-name "GetClassLongA" , :c-modifiers "__stdcall")

(define-c-function gettopwindow inline-only
  parameter hwnd :: <hwnd>
  result value :: <hwnd>
  :c-name "GetTopWindow" , :c-modifiers "__stdcall")

(define-c-function getwindow inline-only
  parameter hwnd :: <hwnd>
  parameter ucmd :: <uint>
  result value :: <hwnd>
  :c-name "GetWindow" , :c-modifiers "__stdcall")

(define-c-function loadbitmap inline-only
  parameter hinstance :: <hinstance>
  parameter lpbitmapname :: <lpcstr>
  result value :: <hbitmap>
  :c-name "LoadBitmapA" , :c-modifiers "__stdcall")

(define-c-function loadcursor inline-only
  parameter hinstance :: <hinstance>
  parameter lpcursorname :: <lpcstr>
  result value :: <hcursor>
  :c-name "LoadCursorA" , :c-modifiers "__stdcall")

(define-c-function loadicon inline-only
  parameter hinstance :: <hinstance>
  parameter lpiconname :: <lpcstr>
  result value :: <hicon>
  :c-name "LoadIconA" , :c-modifiers "__stdcall")

(define-c-function loadimage inline-only
  parameter hinstance1 :: <hinstance>
  parameter lpcstr2 :: <lpcstr>
  parameter uint3 :: <uint>
  parameter int4 :: <c-int>
  parameter int5 :: <c-int>
  parameter uint6 :: <uint>
  result value :: <handle>
  :c-name "LoadImageA" , :c-modifiers "__stdcall")

(define-c-function drawiconex inline-only
  parameter hdc :: <hdc>
  parameter xleft :: <c-int>
  parameter ytop :: <c-int>
  parameter hicon :: <hicon>
  parameter cxwidth :: <c-int>
  parameter cywidth :: <c-int>
  parameter istepifanicur :: <uint>
  parameter hbrflickerfreedraw :: <hbrush>
  parameter diflags :: <uint>
  result value :: <bool>
  :c-name "DrawIconEx" , :c-modifiers "__stdcall")

(define-c-function geticoninfo inline-only
  parameter hicon :: <hicon>
  parameter piconinfo :: <lpiconinfo>
  result value :: <bool>
  :c-name "GetIconInfo" , :c-modifiers "__stdcall")

(define-c-function enumresourcetypes inline-only
  parameter hmodule :: <hmodule>
  parameter lpenumfunc :: <c-function-pointer>
  parameter lparam :: <long>
  result value :: <bool>
  :c-name "EnumResourceTypesA" , :c-modifiers "__stdcall")

(define-c-function enumresourcenames inline-only
  parameter hmodule :: <hmodule>
  parameter lptype :: <lpcstr>
  parameter lpenumfunc :: <c-function-pointer>
  parameter lparam :: <long>
  result value :: <bool>
  :c-name "EnumResourceNamesA" , :c-modifiers "__stdcall")

(define-c-function enumresourcelanguages inline-only
  parameter hmodule :: <hmodule>
  parameter lptype :: <lpcstr>
  parameter lpname :: <lpcstr>
  parameter lpenumfunc :: <c-function-pointer>
  parameter lparam :: <long>
  result value :: <bool>
  :c-name "EnumResourceLanguagesA" , :c-modifiers "__stdcall")

(define-c-function findresourceex inline-only
  parameter hmodule :: <hmodule>
  parameter lptype :: <lpcstr>
  parameter lpname :: <lpcstr>
  parameter wlanguage :: <word>
  result value :: <hrsrc>
  :c-name "FindResourceExA" , :c-modifiers "__stdcall")

(define-c-function loadresource inline-only
  parameter hmodule :: <hmodule>
  parameter hresinfo :: <hrsrc>
  result value :: <hglobal>
  :c-name "LoadResource" , :c-modifiers "__stdcall")

(define-c-function sizeofresource inline-only
  parameter hmodule :: <hmodule>
  parameter hresinfo :: <hrsrc>
  result value :: <dword>
  :c-name "SizeofResource" , :c-modifiers "__stdcall")

(define-c-function isdialogmessage inline-only
  parameter hdlg :: <hwnd>
  parameter lpmsg :: <lpmsg>
  result value :: <bool>
  :c-name "IsDialogMessageA" , :c-modifiers "__stdcall")

(define-c-function setscrollinfo inline-only
  parameter hwnd1 :: <hwnd>
  parameter int2 :: <c-int>
  parameter lpcscrollinfo3 :: <lpscrollinfo>
  parameter bool4 :: <bool>
  result value :: <c-int>
  :c-name "SetScrollInfo" , :c-modifiers "__stdcall")

(define-c-function winhelp inline-only
  parameter hwndmain :: <hwnd>
  parameter lpszhelp :: <lpcstr>
  parameter ucommand :: <uint>
  parameter dwdata :: <c-both-unsigned-long>
  result value :: <bool>
  :c-name "WinHelpA" , :c-modifiers "__stdcall")

(defun createdialog (hinstance lpname hwndparent
                                    lpdialogfunc) (declare (dylan-modifiers inline))
  (createdialogparam hinstance lpname hwndparent lpdialogfunc 0))

(define-c-function createdialogparam inline-only
  parameter hinstance :: <hinstance>
  parameter lptemplatename :: <lpcstr>
  parameter hwndparent :: <hwnd>
  parameter lpdialogfunc :: <c-function-pointer>
  parameter dwinitparam :: <lparam>
  result value :: <hwnd>
  :c-name "CreateDialogParamA" , :c-modifiers "__stdcall")

(define-c-function getnextwindow
  parameter hwnd :: <hwnd>
  parameter ucmd :: <uint>
  result value :: <hwnd>
  :c-name "GetWindow" , :c-modifiers "__stdcall")

(define-c-function createwindowex
  parameter dwexstyle :: <dword>
  parameter lpclassname :: <lpcstr>
  parameter lpwindowname :: <lpcstr>
  parameter dwstyle :: <c-both-int> ; was <DWORD>
  parameter x :: <c-both-int> ; was <C-int>
  parameter y :: <c-both-int>
  parameter nwidth :: <c-both-int>
  parameter nheight :: <c-both-int>
  parameter hwndparent :: <hwnd>
  parameter hmenu :: <hmenu>
  parameter hinstance :: <hinstance>
  parameter lpparam :: <lpvoid>
  result value :: <hwnd>
  :c-name "CreateWindowExA" , :c-modifiers "__stdcall")

(define-c-function getopenfilename inline-only
  parameter lpopenfilenamea1 :: <lpopenfilename>
  result value :: <bool>
  :c-name "GetOpenFileNameA" , :c-modifiers "__stdcall")

(define-c-function getsavefilename inline-only
  parameter lpopenfilenamea1 :: <lpopenfilename>
  result value :: <bool>
  :c-name "GetSaveFileNameA" , :c-modifiers "__stdcall")

(define-c-function choosecolor inline-only
  parameter lpchoosecolora1 :: <lpchoosecolor>
  result value :: <bool>
  :c-name "ChooseColorA" , :c-modifiers "__stdcall")

(define-c-function choosefont inline-only
  parameter lpchoosefonta1 :: <lpchoosefont>
  result value :: <bool>
  :c-name "ChooseFontA" , :c-modifiers "__stdcall")

(define-c-function printdlg inline-only
  parameter lpprintdlga1 :: <lpprintdlg>
  result value :: <bool>
  :c-name "PrintDlgA" , :c-modifiers "__stdcall")

(define-c-function commdlgextendederror inline-only
  result value :: <dword>
  :c-name "CommDlgExtendedError" , :c-modifiers "__stdcall")

(define-c-function initcommoncontrols inline-only
  :c-name "InitCommonControls" , :c-modifiers "__stdcall")

(define-c-function imagelist-create inline-only
  parameter cx :: <c-int>
  parameter cy :: <c-int>
  parameter flags :: <uint>
  parameter cinitial :: <c-int>
  parameter cgrow :: <c-int>
  result value :: <himagelist>
  :c-name "ImageList_Create" , :c-modifiers "__stdcall")

(define-c-function imagelist-destroy inline-only
  parameter himl :: <himagelist>
  result value :: <bool>
  :c-name "ImageList_Destroy" , :c-modifiers "__stdcall")

(define-c-function imagelist-add inline-only
  parameter himl :: <himagelist>
  parameter hbmimage :: <hbitmap>
  parameter hbmmask :: <hbitmap>
  result value :: <c-int>
  :c-name "ImageList_Add" , :c-modifiers "__stdcall")

(define-c-function imagelist-replaceicon inline-only
  parameter himl :: <himagelist>
  parameter i :: <c-int>
  parameter hicon :: <hicon>
  result value :: <c-int>
  :c-name "ImageList_ReplaceIcon" , :c-modifiers "__stdcall")

(defun imagelist-addicon (himl hicon) (declare (dylan-modifiers inline-only))
  (imagelist-replaceicon himl -1 hicon))

(define-c-function htmlhelp
  parameter hwndcaller :: <hwnd>
  parameter hh/pszfile :: <lpcstr>
  parameter ucommand :: <uint>
  parameter dwdata :: <dword>
  result value :: <hwnd>
  :c-name "HtmlHelpA" , :c-modifiers "__stdcall")

(define-c-function regclosekey inline-only
  parameter hkey :: <hkey>
  result value :: <long>
  :c-name "RegCloseKey" , :c-modifiers "__stdcall")

(define-c-function regopenkeyex inline-only
  parameter hkey :: <hkey>
  parameter lpsubkey :: <lpcstr>
  parameter uloptions :: <dword>
  parameter samdesired :: <dword>
  output parameter phkresult :: <phkey>
  result value :: <long>
  :c-name "RegOpenKeyExA" , :c-modifiers "__stdcall")

(define-c-function createactctx inline-only
  :indirect t
  parameter pactctx :: <pcactctx>
  result hactctx :: <handle>
  :c-modifiers "__stdcall")

(define-c-function activateactctx inline-only
  :indirect t
  parameter hactctx :: <handle>
  output parameter lpcookie :: <dword**>
  result value :: <bool>
  :c-modifiers "__stdcall")

(define-c-function formatmessage
  parameter dwflags :: <dword>
  parameter lpsource :: <lpcvoid>
  parameter dwmessageid :: <dword>
  parameter dwlanguageid :: <dword>
  parameter lpbuffer :: <lpstr>
  parameter nsize :: <dword>
  parameter _dummy :: <c-pointer> ; va_list *Arguments
  result val :: <dword>
  :c-name "FormatMessageA" , :c-modifiers "__stdcall")

(defun win32-error-message
    ((error-code <ffi-integer-or-machine-word>))
 (declare (dylan-results (message (false-or <byte-string>))))
  (let ((buf-size 600)) (declare (dylan-type buf-size <integer>)))
  (with-stack-structure buffer :: <lptstr> :size buf-size
    (let ((length
      (formatmessage (logior $format-message-from-system
                           $format-message-ignore-inserts)
                    $null-void
                    error-code
                    $lang-user-default
                    buffer
                    buf-size
                    $null-void))) (declare (dylan-type length <integer>)))
    (cond ((<= length 0)
      nil)
    (t
      (let ((last (- length 1))) (declare (dylan-type last <integer>)))
      (loop while (and (>= last 0) (<= (aref buffer last) #\Return)) do (setf (aref ; remove trailing CRLF
        buffer last) #\Null)
        (setf last (- last 1)))
      (as <byte-string> buffer)))))


(defun application-instance-handle () (declare (dylan-results (hinstance <hinstance>)))
  (pointer-cast <hinstance> (getmodulehandle $null-string)))

(defun application-show-window () (declare (dylan-results (ncmdshow <signed-int>)))
  (with-stack-structure startup-info :: <lpstartupinfo>
    (setf (dwflags-value startup-info) 0)
    (getstartupinfo startup-info)
    (cond ((not (zero? (%logand (dwflags-value startup-info) $startf-useshowwindow)))
      (wshowwindow-value startup-info))
    (t
      10)                        ;---*** $SW-SHOWDEFAULT
    )))

