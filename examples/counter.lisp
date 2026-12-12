(in-package #:cl-user)

(defpackage #:counter
  (:use #:cl)
  (:export
   #:counter-state
   #:counter-value
   #:make-counter-state
   #:increment-counter
   #:decrement-counter
   #:reset-counter
   #:main))

(in-package #:counter)

(defstruct (counter-state (:constructor %make-counter-state))
  (value 0 :type integer))

(defun make-counter-state (&optional (initial-value 0))
  (%make-counter-state :value initial-value))

(defun increment-counter (state &optional (delta 1))
  (incf (counter-state-value state) delta)
  (counter-state-value state))

(defun decrement-counter (state &optional (delta 1))
  (decf (counter-state-value state) delta)
  (counter-state-value state))

(defun reset-counter (state &optional (value 0))
  (setf (counter-state-value state) value))

(defun counter-value (state)
  (counter-state-value state))

(defun main ()
  ;; Connect your counter state, menu/actions (via gui-menu), and
  ;; (gui-window-gtk:window-main ...) here once your window/draw hooks are wired.
  (let ((state (make-counter-state)))
    (gui-window-gtk:window-main state)))
