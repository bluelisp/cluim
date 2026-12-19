;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim.reference-tests)

(export 'run-upstream-command-tests)

;/ Command class tests

(defmethod make-test-instance ((class (eql 'command-decorator)))
  (make-instance class :object "Dummy Object" :type t))

(defmethod make-test-instance ((class (eql 'functional-command)))
  (make-instance class :server "Dummy Server" :function (constantly nil)))

(defun test-<command> ()
  ;---*** Fill this in...
  ;---*** Maybe get this from the commands test suite?
  (check-true "functional-command is a command" (subtypep 'functional-command 'command)))

(defun test-<functional-command> ()
  ;---*** Fill this in...
  (check-true "test functional command"
              (typep (make-test-instance 'functional-command) 'functional-command)))

(defun test-<command-decorator> ()
  ;---*** Fill this in...
  (check-equal "test command decorator"
               (decorator-object (make-test-instance 'command-decorator)) "Dummy Object"))

(defun test-<command-table> ()
  ;---*** Fill this in...
  (check-true "test command table"
              (typep (make-instance 'command-table :name :reference-test) 'command-table)))


;/ Command tests

(defun simple-commands-test ()
  (let* ((frame (make-test-frame 'test-frame))
         (invoked nil)
         (command (make-instance 'functional-command :server frame
                                 :function (lambda (server) (setf invoked (eq server frame))))))
    (unwind-protect
         (progn
           (execute-command command)
           (check-true "Execute command" invoked))
      (destroy-frame frame))))


;/ Command table tests

(defun command-tables-test ()
  (let ((table (make-instance 'command-table :name :test-command-table))
        (callback (constantly nil)))
    (dolist (entry (list (cons "function" callback)
                         (cons "command class" 'functional-command)
                         (cons "command" (make-instance 'functional-command :server nil
                                                        :function callback))))
      (let ((name (car entry))
            (command (cdr entry)))
        (add-command table command)
        (check-true (concatenate 'string "Add " name " to command-table")
                    (command-present-p table command))
        (remove-command table command)
        (check-false (concatenate 'string "Remove " name " from command-table")
                     (command-present-p table command))))))


;/ Command table menu handling

(defparameter *test-command-menus* (vector (vector "Identity" #'identity) (vector "First" #'first)))

(defun command-table-menus-test ()
  (let ((table (make-instance 'command-table :name :test-command-table)))
    (loop for command-data across *test-command-menus* do
      (add-command-table-menu-item table (aref command-data 0) 'command (aref command-data 1)))
    (let* ((menus (make-menus-from-command-table table nil (find-test-frame-manager) :label "Test"))
           (menu (and (= (length menus) 1) (elt menus 0))))
      (check-true "Command table menu created" (typep menu 'menu))
      (check-equal "Command table menu label" (gadget-label menu) "Test")
      (let ((items (sheet-children menu)))
        (check-equal "Command table menu correct size" (length items) (length *test-command-menus*))
        (loop for item in (coerce items 'list)
              for command-data across *test-command-menus*
              for count from 0 do
          (check-equal (format nil "Command table menu item ~D label" count)
                       (gadget-label item) (aref command-data 0))
          (check-true (format nil "Command table menu item ~D callback" count)
                      (gadget-activate-callback item))))
      menus)))


;/ Define the commands test suite

(defun live-command-bars-test ()
  (let* ((table (make-command-table :name :reference-command-bars))
         (frame (make-test-frame 'test-frame :layout (make-instance 'test-list-box)
                                 :command-table table))
         (command (constantly nil)))
    (unwind-protect
         (progn
           (add-command-table-menu-item table "First" 'function command :image "First")
           (check-true "Live command menu" (sheet-ancestor-p (frame-menu-bar frame)
                                                           (top-level-sheet frame)))
           (check-true "Live command tool bar" (sheet-ancestor-p (frame-tool-bar frame)
                                                               (top-level-sheet frame)))
           (let ((gadgets nil))
             (do-command-menu-gadgets (lambda (gadget) (push gadget gadgets)) frame command)
             (check-equal "Command present in menu and tool bar" (length gadgets) 2)
             (setf (command-enabled-p command frame) nil)
             (check-true "Both command gadgets disabled"
                         (every (lambda (gadget) (not (gadget-enabled-p gadget))) gadgets)))
           (remove-command-table-menu-item table "First")
           (check-false "Generated menu removed" (frame-menu-bar frame))
           (check-false "Generated tool bar removed" (frame-tool-bar frame)))
      (destroy-frame frame))))

(defun run-upstream-command-tests ()
  (test-<command>)
  (test-<functional-command>)
  (test-<command-decorator>)
  (test-<command-table>)
  (simple-commands-test)
  (command-tables-test)
  (command-table-menus-test)
  (live-command-bars-test)
  (check-true "Standard File table exposes Exit"
              (command-present-p *standard-file-command-table* #'exit-frame))
  (multiple-value-bind (completion matched value count)
      (complete-from-sequence "sc we m" '(("Scott Wesley McKay" :person) ("Single White Male" :other))
                              '(#\Space #\-))
    (check-equal "Frame command completion" completion "Scott Wesley McKay")
    (check-true "Frame command completion matched" matched)
    (check-equal "Frame command completion value" value :person)
    (check-equal "Frame command completion count" count 1)))
