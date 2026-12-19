(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))

(in-package #:cluim.barium)

(defun chooser-key (&rest arguments)
  (uiop:run-program (cons "xdotool" arguments)))

(defun chooser-live-widget (port dialog type)
  (loop for sheet being the hash-keys of (native-widgets port dialog)
        using (hash-value widget)
        when (typep sheet type) return (values sheet widget)))

(defun test-native-color-chooser ()
  (let* ((owner (make-instance 'simple-frame :title "Color Owner" :width 200 :height 80
                               :layout (make-instance 'row-layout)))
         (opened 0)
         (port (make-instance
                'barium-port :focus-policy :click-to-select
                :on-open
                (lambda (port frame)
                  (if (eq frame owner)
                      (call-after-port-delay
                       port 1/5
                       (lambda ()
                         (multiple-value-bind (color accepted)
                             (choose-color :owner owner :initial-color +red+ :allow-transparent-p nil)
                           (assert accepted)
                           (assert (string= "#1234A080" (cluim::color-hex-string color))))
                         (assert (frame-enabled-p owner))
                         (exit-frame owner)))
                      (let ((stage (incf opened)))
                        (assert (typep frame 'dialog-frame))
                        (when (= stage 1)
                          (assert (eq owner (frame-owner frame)))
                          (assert (not (frame-enabled-p owner))))
                        (call-after-port-delay
                         port 1/5
                         (lambda ()
                           (let ((xid (write-to-string (barium:widget-xwin (native-window port frame)))))
                             (chooser-key "windowfocus" xid)
                             (if (= stage 1)
                                 (progn
                                   (chooser-key "key" "ctrl+a")
                                   (chooser-key "type" "#invalid")
                                   (chooser-key "key" "Return")
                                   (call-after-port-delay
                                    port 1/5
                                    (lambda ()
                                      (assert (frame-running-p port frame))
                                      (assert (search "Invalid" (gadget-label
                                                                 (chooser-live-widget port frame 'label))))
                                      (chooser-key "key" "ctrl+a")
                                      (chooser-key "type" "#1234a080")
                                      (chooser-key "key" "Return"))))
                                 (chooser-key "key" "Escape")))))
                        (call-after-port-delay
                         port 4 (lambda () (when (frame-running-p port frame)
                                             (error "Color dialog did not close at stage ~D." stage))))))))))
    (start-frame owner :port port)
    (let ((cluim::*port* port))
      (assert (equal '(nil nil) (multiple-value-list (choose-color)))))
    (assert (= 2 opened))))

(test-native-color-chooser)
(format t "~&Owned and standalone color chooser tests passed.~%")
