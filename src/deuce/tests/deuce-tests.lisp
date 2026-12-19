;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defun run-tests ()
  (mapc #'funcall (list #'test-points #'test-motion #'test-deletion #'test-insertion #'test-shared-interval-insertion
                        #'test-diagram-insertion
                        #'search-suite #'test-history #'test-kill-ring-history #'test-files #'test-save-as #'test-modes-and-replace #'line-suite
                        #'stream-suite #'test-live-interval-stream #'syntax-suite #'test-list-syntax-motion
                        #'interval-creation-test #'interval-characters-test #'interval-contents-test
                        #'section-lines-test #'section-contents-test #'buffer-creation-test
                        #'buffer-source-sections-test #'source-mode-section-types-test #'test-resectioning
                        #'test-reload-source-layout #'test-shared-view-save-as
                        #'test-generated-definition-view #'test-source-header-traversal
                        #'buffer-change-test #'buffer-backup-test #'test-save-as-mode #'buffer-structure-test #'buffer-characters-test
                        #'test-shared-revisions #'motion-over-test #'motion-basic-scan-test #'motion-bp-info-test #'test-skipped-line-positions #'test-minor-modes #'test-dylan-syntax #'test-xml-syntax #'test-source-edits #'test-line-commands #'test-interactors))
  (format t "~&Deuce: headless test groups passed.~%")
  t)
