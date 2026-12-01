(defpackage #:clops-gui-tests
  (:use #:cl
        #:fiveam
        #:gui-app)
  (:shadow #:run-all-tests)
  (:export #:run!
           #:run-all-tests
           #:clops-gui-suite))
