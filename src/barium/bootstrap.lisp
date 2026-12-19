(require :asdf)

(let* ((root (uiop:pathname-parent-directory-pathname
              (uiop:pathname-parent-directory-pathname
               (uiop:pathname-directory-pathname *load-truename*))))
       (setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
       (directory (uiop:getenv "BARIUM_DIR")))
  (when (and (not (find-package :ql)) (probe-file setup)) (load setup))
  (when directory
    (pushnew (uiop:ensure-directory-pathname directory) asdf:*central-registry* :test #'equal))
  (asdf:load-asd (merge-pathnames "cluim.asd" root))
  (unless (asdf:find-system "barium" nil)
    (error "Register Barium with ASDF or set BARIUM_DIR to its checkout."))
  #+ccl
  (when (and (not (find-package :barium))
             (not (fboundp (find-symbol "ADD-PACKAGE-LOCAL-NICKNAME" :ccl))))
    (unless (find-package :ql)
      (error "Loading Barium on this version of CCL requires Quicklisp."))
    (load (merge-pathnames "src/barium/ccl-compat.lisp" root))
    (push (uiop:symbol-call :cluim.ccl-compat :load-barium
                            (asdf:system-source-directory "barium"))
          asdf:*central-registry*))
  (if (find-package :ql)
      (uiop:symbol-call :ql :quickload "cluim")
      (asdf:load-system "cluim")))
