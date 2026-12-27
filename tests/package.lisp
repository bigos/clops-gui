(defpackage #:clops-gui-tests
  (:use #:cl
        #:fiveam
        #:gui-app)
  (:export #:run!
           #:run-the-tests
           #:run-the-headless-tests
           #:run-gtk4-tests
           #:clops-gui-suite
           #:clops-gui-headless-suite
           #:clops-gui-gui-suite))

(in-package #:clops-gui-tests)

(def-suite clops-gui-suite
  :description "Top-level test suite for clops-gui (headless + GUI).")

(def-suite clops-gui-headless-suite
  :description "Headless unit and Cairo/boxes tests for clops-gui.")

(def-suite clops-gui-gui-suite
  :description "GTK4/GIO/GIR simulation and state tests for clops-gui.")

(defun run-the-tests ()
  (let ((headless-ok (run! 'clops-gui-headless-suite))
        (gui-ok (run! 'clops-gui-gui-suite)))
    (and headless-ok gui-ok t)))

(defun run-the-headless-tests ()
  (run! 'clops-gui-headless-suite))

(defun run-gtk4-tests ()
  (run! 'clops-gui-gui-suite))
