(require :asdf)

(defpackage #:cluim.ccl-compat
  (:use #:cl)
  (:export #:load-barium))
(in-package #:cluim.ccl-compat)

#+ccl
(defun needs-compatibility-p ()
  (not (fboundp (find-symbol "ADD-PACKAGE-LOCAL-NICKNAME" :ccl))))

#+ccl
(defun prepare-linux-copy (source destination)
  (uiop:symbol-call :ql :quickload :cl-ppcre)
  (flet ((rewrite (input output)
           (let ((text (uiop:read-file-string input :external-format :utf-8)))
             (when (string= (pathname-name input) "package")
               (setf text (uiop:symbol-call
                           :cl-ppcre :regex-replace-all
                           "(?mi)^ +\\(:local-nicknames(?:\\s+\\(:[a-z.]+\\s+:[a-z.\\-]+\\))+\\)\\r?\\n"
                           text ""))
               (when (search ":local-nicknames" text)
                 (error "Unrecognized local nickname declaration in ~A" input)))
             (dolist (entry '(("posix" . "barium-base.posix")
                              ("cg.pathnames" . "com.gigamonkeys.pathnames")
                              ("base" . "barium-base")
                              ("cairo" . "barium.cairo")
                              ("glx" . "barium.glx")
                              ("xft" . "barium.xft")
                              ("xlib" . "barium.xlib")))
               (setf text (uiop:symbol-call
                           :cl-ppcre :regex-replace-all
                           (format nil "(?i)(?<![\\w.\\-])~A:"
                                   (uiop:symbol-call :cl-ppcre :quote-meta-chars
                                                     (car entry)))
                           text (concatenate 'string (cdr entry) ":"))))
             (with-open-file (stream output :direction :output
                                    :if-exists :error :external-format :utf-8)
               (write-string text stream))))
         (copy-file (name)
           (uiop:copy-file (merge-pathnames name source)
                           (ensure-directories-exist (merge-pathnames name destination)))))
    (dolist (name '("barium.asd" "barium-base.asd" "ext/Makefile"
                    "ext/barium-ext.c" "ext/barium-ext.h" "ext/test-main.c"))
      (copy-file name))
    (dolist (directory '("base/" "src/" "src/bindings/"))
      (dolist (file (uiop:directory-files (merge-pathnames directory source) "*.lisp"))
        (rewrite file (ensure-directories-exist
                       (merge-pathnames (enough-namestring file source) destination)))))))

(defun load-barium (directory)
  "Quickload Barium. On old CCL/Linux, load a private source copy instead.
Returns the source directory actually used. Do not mix the original and copied
systems in one Lisp session. The private directory can be removed after exit."
  (let ((source (truename (uiop:ensure-directory-pathname directory))))
    #+ccl
    (when (needs-compatibility-p)
      (unless (member :linux *features*)
        (error "The old CCL Barium bootstrap is only supported on Linux."))
      (when (find-package :barium-base.posix)
        (error "Start a fresh CCL session before loading the compatibility copy."))
      (dolist (name '("barium" "barium-base"))
        (let ((definition (merge-pathnames (concatenate 'string name ".asd") source)))
          (unless (search ":version \"0.4.3\"" (uiop:read-file-string definition))
            (error "This bootstrap is intended for Barium 0.4.3; got ~A." definition))))
      (let ((copy (uiop:ensure-directory-pathname
                   (uiop:run-program '("mktemp" "-d" "-t" "cluim-barium.XXXXXXXX")
                                     :output '(:string :stripped t)))))
        (format *trace-output* "~&Barium CCL compatibility copy: ~A~%" copy)
        (prepare-linux-copy source copy)
        (setf source copy)))
    (let ((asdf:*central-registry* (cons source asdf:*central-registry*)))
      (asdf:load-asd (merge-pathnames "barium-base.asd" source))
      (asdf:load-asd (merge-pathnames "barium.asd" source))
      (uiop:symbol-call :ql :quickload :barium))
    source))
