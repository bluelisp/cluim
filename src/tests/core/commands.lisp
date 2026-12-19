;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command class tests

(defmethod make-test-instance
    ((class (subclass <command-decorator>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <command-decorator>)))
  (make class :object "Dummy Object" :type <object>))

(defmethod make-test-instance
    ((class (subclass <functional-command>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <functional-command>)))
  (make class :server "Dummy Server" :function (always nil)))

(define-test test-<command>
  ;---*** Fill this in...
  ;---*** Maybe get this from the commands test suite?
)

(define-test test-<functional-command>
  ;---*** Fill this in...
)

(define-test test-<command-decorator>
  ;---*** Fill this in...
)

(define-test test-<command-table>
  ;---*** Fill this in...
)


;/ Command tests

(define-test simple-commands-test
  (let ((frame (make-test-frame <test-frame>))))
  (let ((command (make <functional-command> :function test-callback :server frame))))
  (prepare-for-test-callback)
  (execute-command command)
  (check-true "Execute command" (test-callback-invoked?)))


;/ Command table tests

(define-test command-tables-test
  (let ((command-table (make <command-table> :name :|Test Command Table|))))
  (let ((command test-callback)))
  (add-command command-table command)
  (check-true "Add function to command-table"
             (command-present? command-table command))
  (remove-command command-table command)
  (check-false "Remove function from command-table"
              (command-present? command-table command))
  (let ((command <functional-command>)))
  (add-command command-table command)
  (check-true "Add command class to command-table"
             (command-present? command-table command))
  (remove-command command-table command)
  (check-false "Remove command class from command-table"
              (command-present? command-table command))
  (let ((command (make <functional-command> :function test-callback :server nil))))
  (add-command command-table command)
  (check-true "Add command to command-table"
             (command-present? command-table command))
  (remove-command command-table command)
  (check-false "Remove command from command-table"
              (command-present? command-table command)))


;/ Command table menu handling

(defparameter *test-command-menus* (vector (vector "Identity" identity)
           (vector "First" first)))

(define-test command-table-menus-test
  (let ((command-table (make <command-table> :name :|Test Command Table|))))
  (loop for command-data in *test-command-menus* do
    (add-command-table-menu-item
      command-table (aref command-data 0) <command> (aref command-data 1)))
  (let ((framem (find-test-frame-manager))))
  (let ((menus (make-menus-from-command-table command-table nil framem :label "Test"))))
  (let ((menu (and (equal (size menus) 1) (aref menus 0)))))
  (check-true "Command table menu created" (and menu (instance? menu <menu>)))
  (check-equal "Command table menu label" (gadget-label menu) "Test")
  (let ((menu-items (sheet-children menu))))
  (check-equal "Command table menu correct size"
              (size menu-items) (size *test-command-menus*))
  (loop for item in sheet-children (menu) ,
       command-data in *test-command-menus* ,
       count from 0 do
    (check-equal (format-to-string "Command table menu item %d label" count)
                (aref command-data 0) (gadget-label item))
    (check-true (format-to-string "Command table menu item %d callback" count)
               (not (equal (gadget-activate-callback item) nil))))
  menus)


;/ Define the commands test suite

(define-suite duim-commands-suite
  test simple-commands-test
  test command-tables-test
  test command-table-menus-test)
