(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defpackage #:gui-window-gtk
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:export
   #:*initial-title*
   #:*initial-window-height*
   #:*initial-window-width*
   #:*timeout-period*
   #:clipboard-set-text
   #:clipboard-read-text
   #:close-all-windows-and-quit
   #:present-about-dialog
   #:present-file-open-dialog
   #:present-file-save-dialog
   #:window-main
   #:window-main-async
   #:window-creation-from-menu
   #:window-creation-from-simulation))

(in-package #:gui-window-gtk)

(defparameter *timeout-period* 1000)
(defparameter *initial-window-width* 400)
(defparameter *initial-window-height* 200)
(defparameter *initial-title* "change me")

(defun %active-gtk-window ()
  (let ((app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))))
    (and app (gtk4:application-active-window app))))

;; =========================== clipboard =======================================
(cffi:defcfun ("g_type_from_name" %g-type-from-name) :uint64
  (name :string))

(defvar *%clipboard-read-callbacks* (make-hash-table :test #'eql))
(defvar *%clipboard-read-counter* 0)

(defun %register-clipboard-callback (fn)
  (let ((id (incf *%clipboard-read-counter*)))
    (setf (gethash id *%clipboard-read-callbacks*) fn)
    id))

(defun %pop-clipboard-callback (id)
  (let ((fn (gethash id *%clipboard-read-callbacks*)))
    (remhash id *%clipboard-read-callbacks*)
    fn))

(defun %active-gtk-clipboard ()
  (let* ((raw-win (or (%active-gtk-window)
                      (first (app-windows))))
         (win (cond ((null raw-win) nil)
                    ((typep raw-win 'sb-sys:system-area-pointer)
                     (gobj:pointer-object raw-win 'gtk4:application-window))
                    (t raw-win)))
         (display (and win (gtk4:widget-display win))))
    (when display
      (gdk:display-clipboard display))))

(defun clipboard-set-text (text)
  (check-type text string)
  (let ((cb (%active-gtk-clipboard)))
    (when cb
      (let* ((string-gtype (%g-type-from-name "gchararray"))
             (gv (gir::make-gvalue string-gtype)))
        (unwind-protect
             (progn
               (gir::gvalue-set gv text)
               (gdk:clipboard-set cb gv))
          (gir::gvalue-free gv))))
    text))

(cffi:defcallback %clipboard-read-text-cb :void ((source-object :pointer)
                                                (res :pointer)
                                                (user-data :pointer))
  (let* ((id (cffi:pointer-address user-data))
         (fn (%pop-clipboard-callback id)))
    (when fn
      (handler-case
          (let* ((cb (gobj:pointer-object source-object 'gdk:clipboard))
                 (result (gobj:pointer-object res 'gio:async-result))
                 (text (gdk:clipboard-read-text-finish cb result)))
            (funcall fn text))
        (error (err)
          (format *debug-io* "~&[gui-window-gtk] Clipboard read error: ~S~%" err)
          (funcall fn nil))))))

(defun clipboard-read-text (on-text)
  (check-type on-text function)
  (let ((cb (%active-gtk-clipboard)))
    (if cb
        (let* ((id (%register-clipboard-callback on-text))
               (user-data (cffi:make-pointer id)))
          (gdk:clipboard-read-text-async
           cb
           (cffi:null-pointer)
           (cffi:callback %clipboard-read-text-cb)
           user-data))
        (funcall on-text nil))))

;; =========================== dialogs =========================================
(defun selected-value (selected-file-path) (cons :selected selected-file-path))
(defun closed-value ()                     (cons :cancelled nil))

(cffi:defcallback %save-func :void ((source-object :pointer)
                                    (res :pointer)
                                    (data :pointer))
  (declare (ignore data))
  (format *debug-io* "~&[gui-window-gtk] Running file dialog save callback~%")
  (let* ((dialog (gobj:pointer-object source-object 'gtk4:file-dialog))
         (result (gobj:pointer-object res 'gio:async-result)))
    (handler-case
        (let ((file (gtk4:file-dialog-save-finish dialog result)))
          (format *debug-io* "~&[gui-window-gtk] Selected ~S~%" (gio:file-uri file))
          (when (and gui-app:*client* (gui-app:client-save-file gui-app:*client*))
            (funcall (gui-app:client-save-file gui-app:*client*) (selected-value (gio:file-uri file)))))
      (error (se)
        (format *debug-io* "~&[gui-window-gtk] We had error ~S~%" se)
        (when (and gui-app:*client* (gui-app:client-cancel-save gui-app:*client*))
          (funcall (gui-app:client-cancel-save gui-app:*client*) (closed-value)))))))

(defun present-file-save-dialog (&key title initial-folder initial-file)
  (format *debug-io* "~&[gui-window-gtk] Running save dialog title ~S, folder ~S, file ~S~%"
          title initial-folder initial-file)
  (let ((file-dialog (gtk4:make-file-dialog)))
    (when title
      (setf (gir:property file-dialog 'title) title))
    (when initial-file
      (setf (gir:property file-dialog 'initial-file) (gio:file-new-for-path initial-file)))
    (when initial-folder
      (setf (gir:property file-dialog 'initial-folder) (gio:file-new-for-path initial-folder)))
    (gtk4:file-dialog-save file-dialog
                           (or (%active-gtk-window) (cffi:null-pointer))
                           (cffi:null-pointer)
                           (cffi:callback %save-func)
                           (cffi:null-pointer))))

(cffi:defcallback %open-func :void ((source-object :pointer)
                                    (res :pointer)
                                    (data :pointer))
  (declare (ignore data))
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open callback~%")
  (let* ((dialog (gobj:pointer-object source-object 'gtk4:file-dialog))
         (result (gobj:pointer-object res 'gio:async-result)))
    (handler-case
        (let ((file (gtk4:file-dialog-open-finish dialog result)))
          (format *debug-io* "~&[gui-window-gtk] Result of file ~S~%" (gio:file-uri file))
          (when (and gui-app:*client* (gui-app:client-open-file gui-app:*client*))
            (funcall (gui-app:client-open-file gui-app:*client*) (selected-value (gio:file-uri file)))))
      (error (se)
        (declare (ignore se))
        (when (and gui-app:*client* (gui-app:client-cancel-open gui-app:*client*))
          (funcall (gui-app:client-cancel-open gui-app:*client*) (closed-value)))))))

(defun present-file-open-dialog (&key title initial-folder)
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open~%")
  (let ((file-dialog (gtk4:make-file-dialog)))
    (when title
      (setf (gir:property file-dialog 'title) title))
    (when initial-folder
      (setf (gir:property file-dialog 'initial-folder) (gio:file-new-for-path initial-folder)))
    (gtk4:file-dialog-open file-dialog
                           (or (%active-gtk-window) (cffi:null-pointer))
                           (cffi:null-pointer)
                           (cffi:callback %open-func)
                           (cffi:null-pointer))))

(defun present-about-dialog (data)
  (let ((dialog (about-dialog data))
        (active-win (%active-gtk-window)))
    (setf (gtk4:window-modal-p dialog) t)
    (when active-win
      (setf (gtk4:window-transient-for dialog) active-win))
    (gtk4:window-present dialog)))

(defun about-dialog (data)
  (format *debug-io* "~&[gui-window-gtk] Called about dialog~%")
  (let ((dialog (gtk4:make-about-dialog)))
    (setf (gtk4:about-dialog-authors      dialog) (getf data :authors)
          (gtk4:about-dialog-website      dialog) (getf data :website)
          (gtk4:about-dialog-program-name dialog) (getf data :program-name)
          (gtk4:about-dialog-comments     dialog) (getf data :comments)
          (gtk4:about-dialog-license      dialog) (getf data :license)
          (gtk4:about-dialog-system-information dialog) (getf data :system-information)
          (gtk4:about-dialog-logo-icon-name dialog) (getf data :logo-icon-name))
    (values dialog)))

;; =========================== closing everything ==============================
(defun close-all-windows-and-quit ()
  (let ((app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))))
    (when app
      (loop for aw = (gtk4:application-active-window app)
            until (null aw)
            do (gtk4:window-close aw)))))

;; ============================== app windows ==================================
(defun app-windows ()
  (when (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))
    (let ((app-windows (gtk4:application-windows (gui-app:gtk4-app gui-app:*lisp-app*))))
      (loop for pos from 0 below (glib:glist-length app-windows)
            collect (glib:glist-nth app-windows pos)))))

;; ============================ key event translation ==========================
(defun translate-key-args (args)
  (destructuring-bind (keyval keycode keymods) args
    (list
     (format nil "~A"
             (let ((unicode (gdk:keyval-to-unicode keyval)))
               (if (or (zerop unicode)
                       (member keyval
                               (list gdk:+key-escape+
                                     gdk:+key-backspace+
                                     gdk:+key-delete+)))
                   ""
                   (code-char unicode))))
     (gdk:keyval-name keyval)
     keycode
     (remove-if (lambda (m) (member m '(:num-lock)))
                (loop for modname in '(:shift :caps-lock :ctrl :alt
                                       :num-lock :k6 :win :alt-gr)
                      for x = 0 then (1+ x)
                      for modcode = (mask-field (byte 1 x) keymods)
                      unless (zerop modcode)
                        collect modname)))))

;; ============================ events =========================================
(defun %set-current-focus (lisp-window)
  (when gui-app:*lisp-app*
    (setf (gui-app:current-focus gui-app:*lisp-app*) lisp-window)))

(defun %note-motion (lisp-window x y)
  (when gui-app:*lisp-app*
    (setf (gui-app:mouse-coordinates gui-app:*lisp-app*) (cons x y)
          (gui-app:current-motion gui-app:*lisp-app*) lisp-window))
  (gui-events:de-motion lisp-window x y))

(defun %note-motion-enter (lisp-window x y)
  (when gui-app:*lisp-app*
    (gui-app:mouse-motion-enter lisp-window x y))
  (gui-events:de-motion-enter lisp-window x y))

(defun %note-motion-leave (lisp-window)
  (gui-app:mouse-motion-leave)
  (gui-events:de-motion-leave lisp-window))

(defun %note-button-pressed (lisp-window button x y)
  (when gui-app:*lisp-app*
    (gui-app:mouse-button-pressed button))
  (gui-events:de-pressed lisp-window button x y))

(defun %note-button-released (lisp-window button x y)
  (when gui-app:*lisp-app*
    (gui-app:mouse-button-released button))
  (gui-events:de-released lisp-window button x y))

(defun window-focus-left (lisp-window)
  (%set-current-focus nil)
  (gui-app:mouse-buttons-clear)
  (gui-events:de-focus-leave lisp-window))

(defun %handle-window-close-request (window)
  (when gui-app:*lisp-app*
    (let ((lisp-win (gui-app:window-get gui-app:*lisp-app* window)))
      (if lisp-win
          (progn
            (gui-window:clear-damage lisp-win)
            (setf (gui-window:active-damage-rects lisp-win) '())
            (gui-app:window-remove gui-app:*lisp-app* lisp-win))
          (gui-app:window-remove gui-app:*lisp-app* window)))))

(defun window-events (window lisp-window)
  (let ((key-controller   (gtk4:make-event-controller-key))
        (focus-controller (gtk4:make-event-controller-focus)))

    (gtk4:widget-add-controller window key-controller)
    (gtk4:widget-add-controller window focus-controller)

    (gtk4:connect key-controller "key-pressed"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (%set-current-focus lisp-window)
                    (apply #'gui-events:de-key-pressed
                           (cons lisp-window (translate-key-args args)))))

    (gtk4:connect key-controller "key-released"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-key-released
                           (cons lisp-window (translate-key-args args)))))

    (gtk4:connect focus-controller "enter"
                  (lambda (e &rest args)
                    (declare (ignore e args))
                    (%set-current-focus lisp-window)
                    (gui-events:de-focus-enter lisp-window)))

    (gtk4:connect focus-controller "leave"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (window-focus-left lisp-window))))

  (glib:timeout-add *timeout-period*
                    (lambda (&rest args)
                      (declare (ignore args))
                      (gui-events:de-timeout lisp-window)
