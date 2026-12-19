(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))
(asdf:load-system "cluim/standalone-deuce")

(in-package #:cluim.standalone-deuce)

(defun editor-test-later (function)
  (barium:add-event-source
   (barium-base:make-deferred-lambda (1/3) (funcall function))))

(defun editor-test-input (title &rest actions)
  (uiop:run-program (append (list "xdotool" "search" "--onlyvisible" "--name"
                                 (format nil "^~A$" title) "windowfocus")
                           actions)))

(defun test-native-deuce (path)
  (let* ((stage :opening)
         (frame (make-deuce-frame :scroll-bars t :tool-bar t))
         (opened (namestring path))
         (finished nil))
    (labels ((advance ()
               (ecase stage
                 (:opening
                  (editor-test-input "Deuce" "key" "ctrl+o")
                  (setf stage :open-dialog))
                 (:open-dialog
                  (editor-test-input "Open File" "key" "ctrl+a" "type" opened)
                  (editor-test-input "Open File" "key" "Return")
                  (setf stage :typing))
                 (:typing
                  (assert (equal path (buffer-pathname (frame-editor-buffer frame))))
                  (assert (typep (buffer-major-mode (frame-editor-buffer frame)) 'dylan-mode))
                  (editor-test-input "Deuce" "key" "ctrl+End" "type" " world")
                  (editor-test-input "Deuce" "key" "ctrl+s" "ctrl+f")
                  (setf stage :find-dialog))
                 (:find-dialog
                  (assert (string= "Hello world" (uiop:read-file-string path)))
                  (editor-test-input "Find" "type" "world")
                  (editor-test-input "Find" "key" "Return")
                  (setf stage :selection))
                 (:selection
                  (let ((selection (editor-selection (frame-editor-pane frame))))
                    (assert selection)
                    (assert (string= "world" (interval-text selection))))
                  (editor-test-input "Deuce" "type" "Deuce")
                  (editor-test-input "Deuce" "key" "ctrl+q")
                  (setf stage :unsaved))
                 (:unsaved
                  (assert (buffer-modified-p (frame-editor-buffer frame)))
                  (editor-test-input "Unsaved Changes" "key" "Escape")
                  (setf stage :cancelled))
                 (:cancelled
                  (assert (buffer-modified-p (frame-editor-buffer frame)))
                  (editor-test-input "Deuce" "key" "ctrl+s")
                  (setf stage :saved))
                 (:saved
                  (assert (string= "Hello Deuce" (uiop:read-file-string path)))
                  (editor-test-input "Deuce" "key" "ctrl+a" "ctrl+c" "ctrl+End" "ctrl+v")
                  (setf stage :pasted))
                 (:pasted
                  (assert (string= "Hello DeuceHello Deuce" (buffer-text (frame-editor-buffer frame))))
                  (editor-test-input "Deuce" "key" "ctrl+q")
                  (setf stage :save-on-exit))
                 (:save-on-exit
                  (assert (string= "Hello Deuce" (uiop:read-file-string path)))
                  (setf finished t)
                  (editor-test-input "Unsaved Changes" "key" "s")))
               (unless finished (editor-test-later #'advance)))
             (opened (port opened-frame)
               (declare (ignore port))
               (when (eq frame opened-frame)
                 (assert (typep (frame-menu-bar frame) 'menu-bar))
                 (assert (typep (frame-tool-bar frame) 'tool-bar))
                 (editor-test-later #'advance)
                 (barium:add-event-source
                  (barium-base:make-deferred-lambda (12)
                    (error "Deuce native test timed out in ~S, finished ~S, enabled ~S, status ~S."
                           stage finished (frame-enabled-p frame)
                           (gadget-label (frame-status-bar frame))))))))
      (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'opened)))
    (assert finished)
    (assert (string= "Hello DeuceHello Deuce" (uiop:read-file-string path)))))

(defun test-native-command-sets ()
  (let* ((stage :switch-binding)
         (buffer (make-buffer :major-mode :dylan :text (format nil "define constant alpha = 1;~%alpha beta alpha")))
         (message nil)
         (frame (make-deuce-frame
                 :buffer buffer :scroll-bars t
                 :mail-transport (lambda (draft) (setf message draft) t)))
         (pane (frame-editor-pane frame))
         (finished nil))
    (labels ((key (&rest keys)
               (apply #'editor-test-input "Deuce" "key" keys))
             (type-text (text) (editor-test-input "Deuce" "type" text))
             (advance ()
               (ecase stage
                 (:switch-binding
                  (key "ctrl+F8" "ctrl+End" "ctrl+a" "ctrl+s")
                  (type-text "alpha")
                  (setf stage :search))
                 (:search
                  (assert (eq :emacs (command-set-name (editor-command-set pane))))
                  (assert (string= "alpha" (interval-text (editor-selection pane))))
                  (assert (= 1 (line-number (bp-line (editor-point pane)))))
                  (key "ctrl+s" "ctrl+s" "ctrl+g" "Escape")
                  (setf stage :cancel-search))
                 (:cancel-search
                  (assert (not (editor-incremental-search pane)))
                  (assert (null (editor-selection pane)))
                  (assert (bp= (editor-point pane) (line-start (buffer-line buffer 1))))
                  (key "ctrl+u" "3" "ctrl+f" "ctrl+x" "slash" "p" "Home" "ctrl+x" "j" "p")
                  (setf stage :register))
                 (:register
                  (assert (= 3 (bp-index (editor-point pane))))
                  (key "Home" "ctrl+x" "parenleft")
                  (type-text "[")
                  (key "End")
                  (type-text "]")
                  (key "ctrl+x" "parenright" "Home" "ctrl+x" "e")
                  (setf stage :macro))
                 (:macro
                  (assert (string= "[[alpha beta alpha]]" (line-contents (buffer-line buffer 1))))
                  (key "ctrl+F9" "ctrl+z")
                  (setf stage :windows))
                 (:windows
                  (assert (eq :windows (command-set-name (editor-command-set pane))))
                  (assert (string= "[[alpha beta alpha]" (line-contents (buffer-line buffer 1))))
                  (key "ctrl+alt+d")
                  (setf stage :browse))
                 (:browse
                  (editor-test-input "Browse Definitions" "key" "Return")
                  (setf stage :definition))
                 (:definition
                  (assert (bp= (editor-point pane) (interval-start-bp buffer)))
                  (key "ctrl+3" "ctrl+b")
                  (setf stage :scratch-dialog))
                 (:scratch-dialog
                  (editor-test-input "New Scratch Buffer" "type" "Native scratch")
                  (editor-test-input "New Scratch Buffer" "key" "Return")
                  (setf stage :scratch))
                 (:scratch
                  (let ((scratch (frame-editor-buffer frame)))
                    (assert (string= "Native scratch" (buffer-name scratch)))
                    (assert (typep (buffer-major-mode scratch) 'text-mode))
                    (assert (null (buffer-pathname scratch))))
                  (key "ctrl+alt+t")
                  (type-text "echo shell-output")
                  (key "Return")
                  (setf stage :shell))
                 (:shell
                  (let ((shell (frame-editor-buffer frame)))
                    (assert (typep shell 'shell-buffer))
                    (when (shell-input-active-p shell)
                      (editor-test-later #'advance)
                      (return-from advance nil))
                    (assert (search (format nil "~%shell-output~%") (buffer-text shell))))
                  (key "alt+Up")
                  (setf stage :shell-history))
                 (:shell-history
                  (assert (search "echo shell-output" (interval-text (shell-input-interval (frame-editor-buffer frame)))))
                  (key "alt+Down" "ctrl+Home" "ctrl+shift+End" "ctrl+alt+w")
                  (setf stage :trimmed))
                 (:trimmed
                  (assert (string= "" (buffer-text (frame-editor-buffer frame))))
                  (key "ctrl+alt+m")
                  (setf stage :mail))
                 (:mail
                  (assert (typep (frame-editor-buffer frame) 'mail-buffer))
                  (key "End")
                  (type-text "recipient@example.test")
                  (key "ctrl+End")
                  (type-text "Mail body")
                  (key "ctrl+alt+e")
                  (setf stage :sent))
                 (:sent
                  (assert (string= "recipient@example.test" (mail-header message "To")))
                  (assert (string= "Mail body" (mail-message-body message)))
                  (assert (not (buffer-modified-p (frame-editor-buffer frame))))
                  (key "ctrl+F7" "ctrl+q")
                  (setf stage :discard))
                 (:discard
                  (setf finished t)
                  (editor-test-input "Unsaved Changes" "key" "Return")))
               (unless finished (editor-test-later #'advance)))
             (opened (port opened-frame)
               (declare (ignore port))
               (when (eq frame opened-frame)
                 (editor-test-later #'advance)
                 (barium:add-event-source
                  (barium-base:make-deferred-lambda (15)
                    (error "Deuce command-set test timed out in ~S with status ~S."
                           stage (gadget-label (frame-status-bar frame))))))))
      (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'opened)))
    (assert finished)))

(defun test-linked-editor-frames ()
  (let* ((section (make-section :text "shared"))
         (source (make-buffer :name "Source" :sections (list section)))
         (view (make-buffer :name "View" :sections (list section)))
         (first (make-deuce-frame :buffer source))
         (second (make-deuce-frame :buffer view))
         (done nil))
    (setf (frame-title first) "Deuce source"
          (frame-title second) "Deuce view")
    (labels ((verify-edit ()
               (assert (string= "shared!" (buffer-text view)))
               (assert (search "View *" (gadget-label (frame-status-bar second))))
               (mark-buffer-saved source)
               (mark-buffer-saved view)
               (refresh-editor (frame-editor-pane first))
               (assert (not (search "View *" (gadget-label (frame-status-bar second)))))
               (setf done t)
               (exit-frame second)
               (exit-frame first))
             (opened (port frame)
               (cond ((eq frame first) (start-frame second :port port))
                     ((eq frame second)
                      (editor-test-later
                       (lambda ()
                         (editor-test-input "Deuce source" "key" "ctrl+End" "type" "!")
                         (editor-test-later #'verify-edit)))))))
      (start-frame first :port (make-instance 'cluim.barium:barium-port :on-open #'opened)))
    (assert done)))

(uiop:with-temporary-file (:stream stream :pathname pathname :type "dylan")
  (write-string "Hello" stream)
  :close-stream
  (test-native-deuce pathname))

(format t "~&Native standalone Deuce open, edit, save, find, paste and close passed.~%")

(test-native-command-sets)
(test-linked-editor-frames)
(format t "~&Native Deuce bindings, search, macros, browsing, linked views, shell and mail passed.~%")
