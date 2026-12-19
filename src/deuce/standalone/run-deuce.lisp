(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))
(asdf:load-system "cluim/standalone-deuce")
(destructuring-bind (&optional pathname) (uiop:command-line-arguments)
  (cluim.standalone-deuce:start-deuce :pathname pathname))
