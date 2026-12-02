(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:gui-app)

(defparameter *lisp-app* nil)

;;; ========================== windows =========================================

(defclass/std lisp-app ()
  ((gtk4-app
    :type (or gir::object-instance null))
   (windows :std (make-hash-table))
   (current-motion)
   (current-focus)    ; it is not reliable for the last created window
   (mouse-coordinates)
   (mouse-buttons
    :documentation "List of the mouse buttons currently held, most recently pressed first. Each button appears at most once.")))

(defun make-lisp-app (&optional gtk4-app)
  (make-instance 'lisp-app :gtk4-app gtk4-app))

(defun all-windows ()
    (windows *lisp-app*))

(defmethod current-motion-window-p ((lisp-app lisp-app) (window t))
  (let ((m (gui-window:window-hkey (current-motion lisp-app)))
        (w (gui-window:window-hkey window)))
    (eq m w)))

(defmethod (setf current-focus) :before ((window T) (lisp-app lisp-app))
  (if nil
      (warn "~&??????????????????? setting current focus to ~s ~s~%~%"
            (gui-window:window-hkey window)
            (type-of window))))

(defmethod current-focus-window  ((lisp-app lisp-app) (window t))
  (let ((h (gui-window:window-hkey (current-focus lisp-app)))
        (w (gui-window:window-hkey window)))
    (eq h w)))

(defmethod window-get ((app lisp-app) (window T))
  ;; (warn "existing windows ~S" (loop for k being the hash-key of (windows app) collect k ))
  (gethash (gui-window:window-hkey window)
           (windows app)))

;;; prefix with % for private functions
(defun %window-assert (window)
  (assert (or (typep window 'gir::object-instance)
              (typep window 'sb-sys:system-area-pointer)
              (typep window 'symbol))))

(defmethod window-remove ((app lisp-app) (window T))
  (%window-assert window)
  (if (remhash (gui-window:window-hkey window) (windows app))
      (warn "success, window removed ~S" window)
      (warn "strange, window not removed ~S" window)))

;;; ======================== window mouse handling =============================
(defmethod mouse-motion-enter ((window gui-window:lisp-window)  x y)
  ;; (swank:inspect-in-emacs (list *lisp-app* 'setting-the-windows-args window x y))
  (setf (gui-app:mouse-coordinates gui-app:*lisp-app*) (cons x y))
  (setf (gui-app:current-motion    gui-app:*lisp-app*) window))

(defmethod mouse-motion-leave ()
  (setf (gui-app:mouse-coordinates gui-app:*lisp-app*) nil)
  (setf (gui-app:current-motion   gui-app:*lisp-app*) nil))

(defmethod mouse-button-pressed (button)
  "Record BUTTON as held. Pressing a button that is already held changes nothing,
so a missed release can never pile up. Other held buttons are left alone."
  (pushnew button (mouse-buttons *lisp-app*))
  (values))

(defmethod mouse-button-released (button)
  "Record BUTTON as no longer held. Releasing a button that is not held changes
nothing."
  (setf (mouse-buttons *lisp-app*)
        (remove button (mouse-buttons *lisp-app*)))
  (values))

(defmethod mouse-buttons-clear ()
  "Forget every held button, for example when releases may have been missed."
  (setf (mouse-buttons *lisp-app*) nil)
  (values))

(defmethod mouse-button-held-p ((lisp-app lisp-app) button)
  (and (member button (mouse-buttons lisp-app)) t))

(defmethod mouse-button ((lisp-app lisp-app))
  "Legacy numeric view of the held buttons: the sum of their numbers, 0 when none
are held. The sum cannot tell buttons 1 and 2 held together from button 3 alone,
so prefer MOUSE-BUTTONS or MOUSE-BUTTON-HELD-P."
  (reduce #'+ (mouse-buttons lisp-app)))
