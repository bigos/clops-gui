(defpackage #:gui-events
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:export
   #:de-focus-enter
   #:de-focus-leave
   #:de-key-pressed
   #:de-key-released
   #:de-menu-bool
   #:de-menu-radio
   #:de-menu-simple
   #:de-motion
   #:de-motion-enter
   #:de-motion-leave
   #:de-pressed
   #:de-released
   #:de-resize
   #:de-scroll
   #:de-timeout
   #:process-event))

(in-package #:gui-events)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;; ================================= All defined GUI Events ===========================

(defun de-menu-simple  (lisp-window action-name)           (process-event lisp-window :menu-simple action-name))
(defun de-menu-bool    (lisp-window action-name bool01)    (process-event lisp-window :menu-bool   action-name bool01))
(defun de-menu-radio   (lisp-window action-name radiostr)  (process-event lisp-window :menu-radio  action-name radiostr))
(defun de-motion       (lisp-window x y)                   (process-event lisp-window :motion       x y))
(defun de-motion-enter (lisp-window x y)                   (process-event lisp-window :motion-enter x y))
(defun de-focus-enter  (lisp-window)                       (process-event lisp-window :focus-enter))
(defun de-motion-leave (lisp-window)                       (process-event lisp-window :motion-leave))
(defun de-focus-leave  (lisp-window)                       (process-event lisp-window :focus-leave))
(defun de-pressed      (lisp-window button x y)            (process-event lisp-window :pressed      button x y))
(defun de-released     (lisp-window button x y)            (process-event lisp-window :released     button x y))
(defun de-scroll       (lisp-window dx dy)                 (process-event lisp-window :scroll       dx dy))
(defun de-key-pressed  (lisp-window letter name code mods) (process-event lisp-window :key-pressed  letter name code mods))
(defun de-key-released (lisp-window letter name code mods) (process-event lisp-window :key-released letter name code mods))
(defun de-resize       (lisp-window width height)          (process-event lisp-window :resize       width height))
(defun de-timeout      (lisp-window)                       (process-event lisp-window :timeout))

;;; ======================= update and view ====================================
(defun %sync-app-state (lisp-window event args)
  (let ((app gui-app:*lisp-app*))
    (when app
      (case event
        (:motion
         (destructuring-bind (x y) args
           (setf (gui-app:mouse-coordinates app) (cons x y)
                 (gui-app:current-motion app) lisp-window)))
        (:motion-enter
         (destructuring-bind (x y) args
           (gui-app:mouse-motion-enter lisp-window x y)))
        (:motion-leave
         (gui-app:mouse-motion-leave))
        (:pressed
         (destructuring-bind (button x y) args
           (declare (ignore x y))
           (gui-app:mouse-button-pressed button)))
        (:released
         (destructuring-bind (button x y) args
           (declare (ignore x y))
           (gui-app:mouse-button-released button)))
        (:focus-enter
         (setf (gui-app:current-focus app) lisp-window))
        (:focus-leave
         (when (eql (gui-app:current-focus app) lisp-window)
           (setf (gui-app:current-focus app) nil))
         (gui-app:mouse-buttons-clear))
        (:resize
         (destructuring-bind (w h) args
           (setf (gui-window:dimensions lisp-window) (cons w h))))))))

(defun process-event (lisp-window event &rest args)
  (%sync-app-state lisp-window event args)
  (if (and gui-app:*client* (gui-app:client-process-event gui-app:*client*))
      (funcall (gui-app:client-process-event gui-app:*client*) lisp-window event args)
      (error "GUI client has no process-event function implemented.")))
