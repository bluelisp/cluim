;;; Module:       duim-resource-example
;;; Synopsis:     Example using windows resources in DUIM
;;; Author:       Roman Budzianowski, Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; Dylan declarations corresponding to constants
; in "resource.h" used by "example.rc"

; define constant $IDR-GENERIC         = 101;

; define constant $IDI-APP                 = 102;

; define constant $IDD-ABOUTBOX         = 103;
(defconstant $idd-main-window 104)

(defconstant $id-draw-line 1006)
(defconstant $id-draw-square 1007)
(defconstant $id-draw-area 1008)

(defconstant $id-clear 40018)

; define constant $IDC-WELCOME         = 1005;
; define constant $IDS-WELCOME         = 1009;

; define constant $IDC-FILEDESCRIPTION        = 1000;
; define constant $IDC-PRODUCTVERSION        = 1001;
; define constant $IDC-LEGALCOPYRIGHT        = 1002;
; define constant $IDC-COMPANYNAME        = 1003;
; define constant $IDC-LEGALTRADEMARKS        = 1004;

(defconstant $idm-new 40001)
(defconstant $idm-open 40002)
(defconstant $idm-save 40003)
(defconstant $idm-saveas 40004)
(defconstant $idm-print 40005)
(defconstant $idm-printsetup 40006)
(defconstant $idm-exit 40007)
(defconstant $idm-undo 40008)
; define constant $IDM-CUT                = 40009;
; define constant $IDM-COPY                = 40010;
; define constant $IDM-PASTE                = 40011;
; define constant $IDM-LINK                = 40012;
; define constant $IDM-LINKS                = 40013;
; define constant $IDM-HELPCONTENTS        = 40014;
; define constant $IDM-HELPSEARCH        = 40015;
; define constant $IDM-HELPHELP        = 40016;
(defconstant $idm-about 40017)
