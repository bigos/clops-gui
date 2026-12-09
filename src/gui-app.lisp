(declaim (optimize (speed 0) (safety 3) (debug 3)))
(defpackage #:gui-app
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:export
   #:*client*
   #:*lisp-app*
   #:all-windows
   #:client
   #:client-cancel-open
   #:client-cancel-save
   #:client-draw
   #:client-menu-bar
   #:client-open-file
   #:client-process-event
   #:client-save-file
   #:current-focus
   #:current-focus-window
   #:current-motion
   #:current-motion-window-p
   #:gtk4-app
   #:make-lisp-app
   #:mouse-button-held-p
   #:mouse-button-pressed
   #:mouse-button-released
   #:mouse-buttons
   #:mouse-buttons-clear
   #:mouse-coordinates
   #:mouse-motion-enter
   #:mouse-motion-leave
   #:window-get
   #:window-remove
   #:windows))

(in-package #:gui-app)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defparameter *lisp-app* nil)

;;; ========================== client protocol =================================
(defclass/std client ()
  ((process-event :accessor client-process-event
                  :documentation "Function of (window event args) to dispatch GUI events.")
   (draw          :accessor client-draw
                  :documentation "Function of (window) to draw the canvas.")
   (menu-bar      :accessor client-menu-bar
                  :documentation "Function of (app lisp-window) to build the menu.")
   (open-file     :accessor client-open-file
                  :documentation "Function of (value) when a file is selected.")
   (cancel-open   :accessor client-cancel-open
                  :documentation "Function of (value) when open dialog is cancelled.")
   (save-file     :accessor client-save-file
                  :documentation "Function of (value) when a save path is selected.")
   (cancel-save   :accessor client-cancel-save
                  :documentation "Function of (value) when save dialog is cancelled.")))

(defparameter *client* nil
  "The active client object providing callbacks for the GUI.")

;;; ========================== windows =========================================

(defclass/std lisp-app ()
  ((gtk4-app
    :type (or gir::object-instance null))
   (windows :std (make-hash-table))
   (current-motion)
   (current-focus    ; it is not reliable for the last created window
    )
   (mouse-coordinates)
   (mouse-buttons
    :documentation "List of the mouse buttons currently held, most recently pressed first. Each button appears at most once.")))

(in-package #:gui-app)

(defparameter *lisp-app* nil)

;;; ========================== client protocol =================================
(defclass/std client ()
  ((process-event :accessor client-process-event
                  :documentation "Function of (window event args) to dispatch GUI events.")
   (draw          :accessor client-draw
                  :documentation "Function of (window) to draw the canvas.")
   (menu-bar      :accessor client-menu-bar
                  :documentation "Function of (app lisp-window) to build the menu.")
   (open-file     :accessor client-open-file
                  :documentation "Function of (value) when a file is selected.")
   (cancel-open   :accessor client-cancel-open
                  :documentation "Function of (value) when open dialog is cancelled.")
   (save-file     :accessor client-save-file
                  :documentation "Function of (value) when a save path is selected.")
   (cancel-save   :accessor client-cancel-save
                  :documentation "Function of (value) when save dialog is cancelled.")))

(defparameter *client* nil
  "The active client object providing callbacks for the GUI.")

;;; ========================== windows =========================================

(defclass/std lisp-app ()
  ((gtk4-app
    :type (or gir::object-instance null))
   (windows :std (make-hash-table))
   (current-motion)
   (current-focus    ; it is not reliable for the last created window
    )
   (mouse-coordinates)
   (mouse-buttons
    :documentation "List of the mouse buttons currently held, most recently pressed first. Each button appears at most once.")))

(defun make-lisp-app (&optional gtk4-app)
  (make-instance 'lisp-app :gtk4-app gtk4-app))

(defun %require-app (&optional (app *lisp-app*))
  (check-type app lisp-app)
  app)

(defun %safe-window-hkey (window)
  (when window
    (gui-window:window-hkey window)))

(defun all-windows (&optional (app *lisp-app*))
  (when app
    (windows app)))

(defmethod current-motion-window-p ((lisp-app lisp-app) (window t))
  (let ((m (%safe-window-hkey (current-motion lisp-app)))
        (w (%safe-window-hkey window)))
    (and m w (eql m w))))

(defmethod (setf current-focus) :before ((window t) (lisp-app lisp-app))
  (when nil
    (warn "~&??????????????????? setting current focus to ~s ~s~%~%"
          (%safe-window-hkey window)
          (type-of window))))

(defmethod current-focus-window ((lisp-app lisp-app) (window t))
  (let ((h (%safe-window-hkey (current-focus lisp-app)))
        (w (%safe-window-hkey window)))
    (and h w (eql h w))))

(defmethod window-get ((app lisp-app) (window t))
  (let ((key (%safe-window-hkey window)))
    (when key
      (gethash key (windows app)))))

(defun %window-assert (window)
  (assert (or (typep window 'gui-window:lisp-window)
              (typep window 'gir::object-instance)
              (typep window 'sb-sys:system-area-pointer)
              (typep window 'symbol))
          (window)
          "Unsupported window identifier ~S" window))

(defmethod window-remove ((app lisp-app) (window t))
  (%window-assert window)
  (let ((key (%safe-window-hkey window)))
    (if (and key (remhash key (windows app)))
        (progn
          (when (eql key (%safe-window-hkey (current-focus app)))
            (setf (current-focus app) nil))
          (when (eql key (%safe-window-hkey (current-motion app)))
            (setf (current-motion app) nil))
          t)
        (progn
          (warn "strange, window not removed ~S" window)
          nil))))

;;; ======================== window mouse handling =============================
(defmethod mouse-motion-enter ((window gui-window:lisp-window) x y)
  (let ((app (%require-app)))
    (setf (mouse-coordinates app) (cons x y)
          (current-motion app) window)))

(defmethod mouse-motion-leave ()
  (when *lisp-app*
    (setf (mouse-coordinates *lisp-app*) nil
          (current-motion *lisp-app*) nil)))

(defmethod mouse-button-pressed (button)
  (let ((app (%require-app)))
    (pushnew button (mouse-buttons app))
    (values)))

(defmethod mouse-button-released (button)
  (let ((app (%require-app)))
    (setf (mouse-buttons app)
          (remove button (mouse-buttons app)))
    (values)))

(defmethod mouse-buttons-clear ()
  (when *lisp-app*
    (setf (mouse-buttons *lisp-app*) nil))
  (values))

(defmethod mouse-button-held-p ((lisp-app lisp-app) button)
  (and (member button (mouse-buttons lisp-app)) t))
