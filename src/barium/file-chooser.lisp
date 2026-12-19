(in-package #:cluim.barium)

(defclass barium-frame-manager (portable-frame-manager) ())

(defmethod make-frame-manager ((port barium-port) &key palette (class 'barium-frame-manager))
  (make-instance class :port port :palette palette))

(defmethod cluim::default-chooser-owner ((port barium-port))
  nil)

(defun call-with-file-chooser-owner (port owner function)
  (call-with-native-session
   port
   (lambda ()
     (let* ((frame (etypecase owner
                     ((or null display) nil)
                     (frame owner)
                     (sheet (sheet-frame owner))))
            (window (if frame
                        (native-window port frame)
                        ;; Barium emits the close event on its owner, even for
                        ;; a standalone chooser. Keep this receiver unmapped.
                        (make-instance 'barium:window :exit-on-close-p nil)))
            (enabled-p (and frame (frame-enabled-p frame))))
       (when (and window (or (null frame) (window-frame port window)))
         (unwind-protect
              (progn
                (when frame (setf (frame-enabled-p frame) nil))
                (funcall function window (null frame)))
           (if frame
                (progn
                  (setf (frame-enabled-p frame) enabled-p)
                  (when (window-frame port window) (barium:focus window)))
               (barium:destroy window))))))))

(defun dispose-chooser-window (window)
  (when (barium:widget-xwin window)
    ;; A filter popup can hold an X grab when the owner is closed.
    (loop for popup = (first barium::*grabstack*)
          while (and popup (eq (barium::get-toplevel-window popup) window))
          do (barium:close-window popup))
    (setf barium::*modal-stack* (remove window barium::*modal-stack*))
    (barium:destroy window)))

(defun make-chooser-window (constructor standalone-p)
  ;; In Barium 0.4.3 the widget is added to the modal stack before the
  ;; constructor reads the initial directory, which can fail.
  (let ((previous-modal (first barium::*modal-stack*))
        (window nil))
    (unwind-protect
         (setf window (funcall constructor))
      (let ((modal (first barium::*modal-stack*)))
        (when (and (null window) modal (not (eq modal previous-modal)))
          (dispose-chooser-window modal))))
    (when standalone-p
      (barium.xlib:delete-property barium::*dpy* (barium:widget-xwin window)
                                   (barium:intern-atom :wm_transient_for)))
    ;; Registered keys are normally dispatched by the focused child. The
    ;; window can also receive keys directly, including before focus settles.
    (barium:with-event (window barium:key-press-event ())
      (barium::dispatch-key window barium:key-press-event))
    window))

(defun chooser-widget (root type &optional (predicate (constantly t)))
  (labels ((find-widget (widget)
             (or (and (typep widget type) (funcall predicate widget) widget)
                 (some #'find-widget (barium::widget-children widget)))))
    (or (find-widget root) (error "Missing ~S in the Barium file chooser." type))))

(defun picker-starting-path (default)
  (let* ((path (and default (merge-pathnames (pathname default) (uiop:getcwd))))
         (directory (and path (uiop:directory-exists-p path))))
    (values (uiop:native-namestring
             (or directory
                 (and path (uiop:directory-exists-p (uiop:pathname-directory-pathname path)))
                 (user-homedir-pathname)))
            (and path (not directory) (file-namestring path)))))

(defun barium-file-filters (filters)
  (flet ((glob-regex (pattern)
           (with-output-to-string (regex)
             (loop for char across pattern do
               (case char
                 (#\* (write-string ".*" regex))
                 (#\? (write-char #\. regex))
                 (otherwise (write-string (cl-ppcre:quote-meta-chars (string char)) regex)))))))
    (map 'list (lambda (filter)
                 (destructuring-bind (label &rest patterns) (coerce filter 'list)
                   (cons label (format nil "^(?:~{~A~^|~})$" (mapcar #'glob-regex patterns)))))
         filters)))

(defun configure-directory-picker (dialog location filter select choose)
  (let ((path-label (chooser-widget dialog 'barium:label
                                    (lambda (label) (equal (barium:get-text label) location))))
        (listbox (chooser-widget dialog 'barium:listbox))
        (filter-panel (barium:widget-parent filter)))
    ;; Barium always leaves directories visible, even with a filter that
    ;; matches no files. Remove its fallback filter and hide the dropdown.
    (barium:set-items filter (list (first (barium:get-items filter))))
    (barium:set-active filter nil)
    (barium:grid-detach filter-panel)
    (barium:with-event (dialog barium:map-notify-event ())
      (barium:hide filter-panel))
    ;; Keep Barium's directory navigation on double-click and Return.
    ;; The Select button commits the highlighted directory or the current one.
    (dolist (binding (gethash :clicked (slot-value select 'barium::listeners)))
      (barium:unbind select (first binding)))
    (barium:with-signal select :clicked
      (let* ((path (barium:get-text path-label))
             (index (barium:get-selected listbox))
             (item (and index (nth index (barium:get-items listbox))))
             (directory (uiop:directory-exists-p (if item (concatenate 'string path item) path))))
        (when directory
          (funcall choose (uiop:native-namestring directory))
          (barium:close-window dialog))))))

(defun run-file-picker (port owner standalone-p title caption location
                        &key directory-p freeform-p filename filters default-filter)
  (let* ((token (gensym "PICKER"))
         (selection nil)
         (filter-index nil)
         (closed-p nil)
         (filter nil)
         (dialog (make-chooser-window
                  (lambda ()
                    (barium:file-chooser-dialog
                     owner title :location location :select-caption caption :freeform-entry freeform-p
                     :filters (if directory-p '(("Directories" . "(?!)")) filters)
                     :callback-data token))
                  standalone-p))
         (binding (barium:bind owner 'barium:file-chooser-closed-event
                               (lambda (source event)
                                 (declare (ignore source))
                                 (when (eq token (barium::file-chooser-closed-event-callback-data event))
                                   (setf closed-p t)
                                   (unless directory-p
                                     (setf selection (barium::file-chooser-closed-event-selected-path event)
                                           filter-index (barium:get-selected filter))))))))
    (unwind-protect
         (let* ((entry (chooser-widget dialog 'barium:entry
                                       (lambda (entry) (not (typep (barium:widget-parent entry)
                                                                    'barium:combobox)))))
                (select (chooser-widget dialog 'barium:button
                                        (lambda (button) (equal (barium:get-text button) caption)))))
           (setf filter (chooser-widget dialog 'barium:combobox))
           (unless freeform-p (barium:set-focus-enabled entry nil))
           (if directory-p
               (configure-directory-picker dialog location filter select
                                           (lambda (path) (setf selection path)))
               (let ((listbox (chooser-widget dialog 'barium:listbox)))
                 (when default-filter (barium:set-selected filter default-filter))
                 (when filename (barium:set-text entry filename))
                 (barium:with-signal listbox :selection-changed
                   (let ((index (barium:get-selected listbox)))
                     (when (and index (barium-base:directory-p (nth index (barium:get-items listbox))))
                       (barium:set-text entry ""))))
                 (when freeform-p
                   (barium:with-event (entry barium:key-press-event (keysym))
                     (when (eq keysym :return) (barium:emit select :clicked))))))
           (run-native-loop-until port (lambda () (or closed-p
                                                     (null (barium:widget-xwin dialog))
                                                     (null (barium:widget-xwin owner)))))
           (when (and closed-p selection (barium:widget-xwin owner))
             (values selection (and filter-index (< filter-index (length filters)) filter-index))))
      (barium:unbind owner binding)
      (dispose-chooser-window dialog))))

(defun confirm-file-replacement (port owner standalone-p path)
  (let* ((confirmed-p nil)
         (dialog (make-chooser-window
                  (lambda () (barium:message-dialog
                              owner :title "Replace File?" :modal-p t :close-caption "Cancel"
                              :width 400 :height 90 :padding 10
                              :text (format nil "Replace the existing file ~A?" (file-namestring path))))
                  standalone-p)))
    (unwind-protect
         (let ((replace (make-instance 'barium:button :parent dialog :text "Replace")))
           (barium:grid-attach replace 2 2)
           (barium:with-signal replace :clicked
             (setf confirmed-p t)
             (barium:close-window dialog))
           (run-native-loop-until port (lambda () (or (null (barium:widget-xwin dialog))
                                                     (null (barium:widget-xwin owner)))))
           (and confirmed-p (barium:widget-xwin owner)))
      (dispose-chooser-window dialog))))

(defmethod do-choose-file ((framem barium-frame-manager) owner direction
                           &key title default default-type filters default-filter
                             (selection-mode :single) (if-exists :ask) (if-does-not-exist :ask))
  (check-type selection-mode (eql :single))
  (when default-filter
    (unless (and (typep default-filter '(integer 0)) (< default-filter (length filters)))
      (error "Invalid default file filter index ~S." default-filter)))
  (let ((port (port framem))
        (save-p (eq direction :output))
        (filters (barium-file-filters filters)))
    (multiple-value-bind (location filename) (picker-starting-path default)
      (multiple-value-bind (path filter-index)
          (call-with-file-chooser-owner
           port owner
           (lambda (window standalone-p)
             (multiple-value-bind (selection filter-index)
                 (run-file-picker port window standalone-p
                                  (or title (if save-p "Save File" "Open File"))
                                  (if save-p "Save" "Open") location
                                  :freeform-p (or save-p (eq if-does-not-exist :create))
                                  :filename filename :filters filters :default-filter default-filter)
               (when selection
                 (let ((path (uiop:parse-native-namestring selection)))
                   (when (and save-p default-type (not (pathname-type path)))
                     (setf path (make-pathname :type default-type :defaults path)))
                   (let ((existing-p (uiop:file-exists-p path)))
                     (when (cond
                             ((uiop:directory-exists-p path) nil)
                             ((not save-p) (or existing-p (eq if-does-not-exist :create)))
                             ((not existing-p) t)
                             ((eq if-exists :ask)
                              (confirm-file-replacement port window standalone-p path))
                             (t (not (member if-exists '(nil :error)))))
                       (values (uiop:native-namestring path) filter-index))))))))
        (values path filter-index)))))

(defmethod do-choose-directory ((framem barium-frame-manager) owner &key title default)
  (let ((port (port framem))
        (location (picker-starting-path default)))
    (call-with-file-chooser-owner
     port owner
     (lambda (window standalone-p)
       (values (run-file-picker port window standalone-p
                                (or title "Choose Directory") "Select" location :directory-p t))))))
