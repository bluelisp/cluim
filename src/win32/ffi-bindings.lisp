;;; Module:    win32-duim
;;; Synopsis:  Win32 back-end utilities
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple definitions for freeing things with a COM IMalloc interface.

(define-c-subtype <c-interface> <c-void*> end)
(define-c-pointer-type <c-interface*> => <c-interface>)

(define-c-function imalloc/free
  input parameter this :: <c-interface>
  input parameter pv :: <c-void*>
  :c-name "C_IMalloc_Free")


;/ Definitions for access to some Win32 Shell API functionality
;/--- Maybe put in some win32-XXX library if we ever use more related stuff.

(defconstant <hresult> <machine-word>)
(defconstant $noerror (as <hresult> 0) (declare (dylan-type $noerror <hresult>)))

(defconstant <c-hresult> <c-raw-signed-long>)

(defconstant $bif-returnonlyfsdirs #x0001)
(defconstant $bffm-initialized 1)
(defconstant $bffm-setselectiona (+ $wm-user 102))
(defconstant $bffm-setselection $bffm-setselectiona)

(defconstant <lpbffcallback> <c-function-pointer>)

(define-macro <lpbffcallback>-callback-wrapper
  (dylan-brace (<lpbffcallback>-callback-wrapper ? new:name ? old:name))
    => (dylan-brace (<wndproc>-callback-wrapper ? new ? old)))

(define-c-struct <shitemid>              ; mkid
  slot cb-value :: <ushort>            ; size of identifier, including cb itself
  array slot abid-array :: <c-byte> , :length 1 ,
        :address-getter abid-value
  :pointer-type-name <lpshitemid>
  :c-name "struct _SHITEMID")
(defconstant <lpcshitemid> <lpshitemid>)

(ignore cb-value cb-value-setter
       abid-array abid-array-setter abid-value
       <lpcshitemid>)

(define-c-struct <itemidlist>            ; idl
  slot mkid-value :: <shitemid>        ; list of item identifers
  :pointer-type-name <lpitemidlist>
  :c-name "struct _ITEMIDLIST")
(defconstant <lpcitemidlist> <lpitemidlist>)

(ignore mkid-value mkid-value-setter
       <lpcitemidlist>)

(define-c-struct <browseinfoa>
  slot hwndowner-value :: <hwnd>
  slot pidlroot-value :: <lpcitemidlist>
  slot pszdisplayname-value :: <lpstr>
  slot lpsztitle-value :: <lpcstr>
  slot ulflags-value :: <uint>
  slot lpfn-value :: <lpbffcallback>
  slot lparam-value :: <lparam>
  slot iimage2-value :: <int>
  ; slot iImage-value :: <INT>;        // this name is sealed in win32-controls
  :pointer-type-name <pbrowseinfoa>
  :c-name "struct _browseinfoA")
(defconstant <lpbrowseinfoa> <pbrowseinfoa>)
(defconstant <lpbrowseinfo> <lpbrowseinfoa>)

(ignore hwndowner-value hwndowner-value-setter
       pidlroot-value pidlroot-value-setter
       pszdisplayname-value pszdisplayname-value-setter
       lpsztitle-value lpsztitle-value-setter
       ulflags-value ulflags-value-setter
       lpfn-value lpfn-value-setter
       lparam-value lparam-value-setter
       iimage2-value iimage2-value-setter)

(define-c-function shbrowseforfolder
  parameter lpbi :: <lpbrowseinfoa>
  result value :: <lpitemidlist>
  :c-name "SHBrowseForFolderA" , :c-modifiers "__stdcall")

(define-c-function shgetpathfromidlist
  parameter pidl :: <lpcitemidlist>
  parameter pszpath :: <lpstr>
  result value :: <bool>
  :c-name "SHGetPathFromIDListA" , :c-modifiers "__stdcall")

(define-c-function shgetmalloc
  output parameter ppmalloc :: <c-interface*>
  result value :: <c-hresult>
  :c-name "SHGetMalloc" , :c-modifiers "__stdcall")


;/ Timer proc

(define-macro <timerproc>-callback-wrapper
  (dylan-brace (<timerproc>-callback-wrapper ? new:name ? old:name)) =>
    (dylan-brace define c-callable-wrapper ? new of ? old
        parameter hwnd :: <hwnd>
        parameter umsg :: <uint>
        parameter idevent :: <uint>
        parameter dwtime :: <dword>
        :c-modifiers "__stdcall"
      end c-callable-wrapper))
