;; sbcl --noinform --load ./terminal-test-loader.lisp
;;
;; Exit status: 0 when every check passes, 1 when a check fails or anything
;; fails to load. See it with:  echo $?

;; With the debugger disabled, an unhandled error prints a backtrace and exits
;; with status 1 instead of waiting for input in the debugger.
(sb-ext:disable-debugger)

(format t "~&running terminal test loader~%~%")

(if T
    (progn
      (ql:quickload :clops-gui/tests))
    (progn
      ;; more detailed compilation notes
      (asdf:load-system :clops-gui       :force T)
      (asdf:load-system :clops-gui/tests :force T)))

;; RUN-THE-TESTS returns true only when every check passed.
(sb-ext:exit :code (if (clops-gui-tests:run-the-tests) 0 1))
