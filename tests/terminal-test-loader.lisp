;; sbcl --noinform --load ./terminal-test-loader.lisp

(format t "~&running terminal test loader~%~%")

(if T
    (progn
      (ql:quickload :clops-gui/tests))
    (progn
      ;; more detailed compilation notes
      (asdf:load-system :clops-gui       :force T)
      (asdf:load-system :clops-gui/tests :force T)))

;; (clops-gui-tests:run-the-tests)
(asdf:test-system :clops-gui)

(sb-ext:quit)
