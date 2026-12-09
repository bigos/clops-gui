(declaim (optimize (speed 0) (safety 3) (debug 3)))

;; (ql:quickload :clops-gui)

(in-package #:gui-window-gtk)

(defparameter *timeout-period* 1000)
(defparameter *initial-window-width* 400)
(defparameter *initial-window-height* 200)
(defparameter *client-fn-menu-bar* nil)
(defparameter *initial-title* "change me")
(defparameter *client-fn-open-file* nil)
(defparameter *client-fn-cancel-open-file* nil)
(defparameter *client-fn-save-file* nil)
(defparameter *client-fn-cancel-save-file* nil)

;; =========================== dialogs =========================================
(defun selected-value (selected-file-path) (cons :selected selected-file-path))
(defun closed-value ()                     (cons :closed nil))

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
          (when *client-fn-save-file*
            (funcall *client-fn-save-file* (selected-value (gio:file-uri file)))))
      (error (se)
        (format *debug-io* "~&[gui-window-gtk] We had error ~S~%" se)
        (when *client-fn-cancel-save-file*
          (funcall *client-fn-cancel-save-file* (closed-value)))))))

;;; TODO add filters
;; https://docs.gtk.org/gtk4/method.FileDialog.save.html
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
                           (cffi:null-pointer)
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
          (when *client-fn-open-file*
            (funcall *client-fn-open-file* (selected-value (gio:file-uri file)))))
      (error (se)
        (declare (ignore se))
        (when *client-fn-cancel-open-file*
          (funcall *client-fn-cancel-open-file* (closed-value)))))))

(defun present-file-open-dialog (&key title initial-folder)
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open~%")
  (let ((file-dialog (gtk4:make-file-dialog)))
    (when title
      (setf (gir:property file-dialog 'title) title))
    (when initial-folder
      (setf (gir:property file-dialog 'initial-folder) (gio:file-new-for-path initial-folder)))
    (gtk4:file-dialog-open file-dialog
                           (cffi:null-pointer)
                           (cffi:null-pointer)
                           (cffi:callback %open-func)
                           (cffi:null-pointer))))

(defun present-about-dialog (data)
  (let ((dialog (about-dialog data))
        (app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))))
    (setf (gtk4:window-modal-p dialog) t)
    (when app
      (setf (gtk4:window-transient-for dialog) (gtk4:application-active-window app)))
    ;; I spent some time trying to fix the ugliness of the dialog,
    ;; but it seems to be a problem that only shows on one machine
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
(defun window-focus-left (lisp-window)
  "Called when the window loses keyboard focus. Forget the focused window and any
held mouse buttons, because their release events may never reach us, then tell
the client. The reset happens first so the client sees a consistent state."
  (when gui-app:*lisp-app*
    (setf (gui-app:current-focus gui-app:*lisp-app*) nil))
  (gui-app:mouse-buttons-clear)
  (gui-events:de-focus-leave lisp-window))

(defun window-events (window lisp-window)
  (let ((key-controller   (gtk4:make-event-controller-key))
        (focus-controller (gtk4:make-event-controller-focus)))

    (gtk4:widget-add-controller window key-controller)
    (gtk4:widget-add-controller window focus-controller)

    (gtk4:connect key-controller "key-pressed"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (when gui-app:*lisp-app*
                      (setf (gui-app:current-focus gui-app:*lisp-app*) window))
                    (apply #'gui-events:de-key-pressed
                           (cons lisp-window (translate-key-args args)))))

    (gtk4:connect key-controller "key-released"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-key-released
                           (cons lisp-window (translate-key-args args)))))

    ;; for some reason enter and leave are not reliable and I need to add window as in key-pressed to some events
    (gtk4:connect focus-controller "enter"
                  (lambda (e &rest args)
                    (declare (ignore e args))
                    (when gui-app:*lisp-app*
                      (setf (gui-app:current-focus gui-app:*lisp-app*) window))
                    (gui-events:de-focus-enter lisp-window)))

    (gtk4:connect focus-controller "leave"
                  (lambda (e &rest args)
                    (declare (ignore e args))
                    (window-focus-left lisp-window))))

  (glib:timeout-add *timeout-period*
                    (lambda (&rest args)
                      (declare (ignore args))
                      (gui-events:de-timeout lisp-window)
                      glib:+source-continue+))

  (gtk4:connect window "close-request"
                (lambda (widget &rest args)
                  (declare (ignore widget args))
                  (when gui-app:*lisp-app*
                    (gui-app:window-remove gui-app:*lisp-app* window))
                  (gtk4:window-close window))))

(defun canvas-events (canvas lisp-window)
  (let ((motion-controller (gtk4:make-event-controller-motion)))
    (gtk4:widget-add-controller canvas motion-controller)

    (gtk4:connect motion-controller "motion"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-motion (cons lisp-window args))))
    (gtk4:connect motion-controller "enter"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-motion-enter (cons lisp-window args))))
    (gtk4:connect motion-controller "leave"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-motion-leave (cons lisp-window args)))))

  (let ((scroll-controller (gtk4:make-event-controller-scroll
                            :flags gtk4:+event-controller-scroll-flags-vertical+)))
    (gtk4:widget-add-controller canvas scroll-controller)
    (gtk4:connect scroll-controller "scroll"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-scroll (cons lisp-window args)))))

  (let ((gesture-click-controller (gtk4:make-gesture-click))
        (click-fn (lambda (event args click-de-fn)
                    (let ((current-button (gtk4:gesture-single-current-button event)))
                      (funcall click-de-fn
                               lisp-window
                               current-button
                               (nth 1 args)
                               (nth 2 args))))))
    ;; make gesture click listen to other mouse buttons as well
    (setf (gtk4:gesture-single-button gesture-click-controller) 0)
    (gtk4:widget-add-controller canvas gesture-click-controller)

    (gtk4:connect gesture-click-controller "pressed"
                  (lambda (event &rest args)
                    (funcall click-fn event args #'gui-events:de-pressed)))
    (gtk4:connect gesture-click-controller "released"
                  (lambda (event &rest args)
                    (funcall click-fn event args #'gui-events:de-released))))

  ;; for some reason resize signal does not work without notify
  (gtk4:connect canvas "notify"
                (lambda (widget &rest args)
                  (declare (ignore widget args))))

  (gtk4:connect canvas "resize"
                (lambda (widget &rest args)
                  (declare (ignore widget))
                  (gui-events:de-resize lisp-window (first args) (second args)))))

;; =============================================================================
;; If you do want true per-window menu bars rather than a shared application
;; menubar, check whether gtk4:make-popover-menu-bar is bound in your cl-gtk4
;; environment and append it to box before canvas.
(defun new-window-for-app (app window-title window-menu-fn lisp-window)
  (let ((window (gtk4:make-application-window :application app))
        ;; allow for the global window-menu-fn to be nil
        ;; making possible windows with different menus
        (menu (when window-menu-fn
                (funcall window-menu-fn app lisp-window))))
    (gtk4:application-add-window app window)

    (when menu
      ;; this is only for F10 menu
      ;; aaargh!!! looks like the menu problem is an accessibility feature
      ;; https://discourse.gnome.org/t/is-it-possible-to-disable-menu-focus/17928/6
      ;; is_sensitive was promising, but I did not find the way to use it with gir
      (setf (gtk4:window-handle-menubar-accel-p window) nil)
      (unless (gtk4:application-menubar app)
        (setf (gtk4:application-menubar app) menu))
      (setf (gtk4:application-window-show-menubar-p window) t
            (gui-window:gir-menu-bar lisp-window) menu))

    (setf (gtk4:window-title window) window-title
          (gtk4:window-default-size window) (list *initial-window-width*
                                                  *initial-window-height*))

    (let ((box (gtk4:make-box :orientation gtk4:+orientation-vertical+
                              :spacing 0)))
      (let ((canvas (gtk4:make-drawing-area)))
        (setf (gtk4:widget-vexpand-p canvas) t
              (gtk4:drawing-area-draw-func canvas) (list (cffi:callback gui-drawing:%draw-func)
                                                         (cffi:null-pointer)
                                                         (cffi:null-pointer)))
        (canvas-events canvas lisp-window)
        ;; looks like using menu make menu steal the focus
        (gtk4:widget-grab-focus canvas)
        (gtk4:box-append box canvas)
        (setf (gui-window:gir-canvas lisp-window) canvas))
      (setf (gtk4:window-child window) box))

    (window-events window lisp-window)

    (format *debug-io* "~&[gui-window-gtk] Actions defined for app ~A~%"
            (gio:action-group-list-actions app))

    (gtk4:window-present window)

    window))

(defun window-activation-and-connection (lisp-app gtk4-app window-title window-menu-fn lisp-window)
  (if gtk4-app
      (let ((new-gtk4-window (new-window-for-app gtk4-app window-title window-menu-fn lisp-window)))
        (setf (gui-window:gir-window lisp-window) new-gtk4-window)
        (setf (gethash (gui-window:window-hkey new-gtk4-window) (gui-app:windows lisp-app)) lisp-window))
      ;; we still need better way of creating simulated windows
      (let ((new-sim-window window-title))
        (setf (gui-window:gir-window lisp-window) new-sim-window)
        (setf (gethash (gui-window:window-hkey new-sim-window) (gui-app:windows lisp-app)) lisp-window))))

(defun window-creation-from-simulation (window-title lisp-window)
  (assert (symbolp window-title))
  (let ((new-window (window-activation-and-connection
                     gui-app:*lisp-app*
                     nil
                     window-title
                     nil
                     lisp-window)))
    (setf (gui-app:current-focus gui-app:*lisp-app*) (gui-window:gir-window new-window))
    new-window))

(defun window-creation-from-menu (window-title &optional window-menu-fn lisp-window)
  (let ((new-window (window-activation-and-connection
                     gui-app:*lisp-app*
                     (gui-app:gtk4-app gui-app:*lisp-app*)
                     window-title
                     window-menu-fn
                     lisp-window)))
    (setf (gui-app:current-focus gui-app:*lisp-app*) (gui-window:gir-window new-window))
    new-window))

(defun window-creation-from-main (app window-title &optional window-menu-fn lisp-window)
  (gtk4:connect app "activate"
                (lambda (app)
                  (let ((new-window (window-activation-and-connection
                                     gui-app:*lisp-app*
                                     app
                                     window-title
                                     window-menu-fn
                                     lisp-window)))
                    (setf (gui-app:current-focus gui-app:*lisp-app*) (gui-window:gir-window new-window))
                    new-window))))

(defun window-main (lisp-window)
  (let ((app (gtk4:make-application :application-id "org.bigos.gtk4-example.better-menu"
                                    :flags gio:+application-flags-flags-none+)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app app))
    (window-creation-from-main app *initial-title* *client-fn-menu-bar* lisp-window)

    (let ((status (gtk4:application-run app nil)))
      ;; cleanup on quitting
      (gobj:object-unref app)
      (setf gui-app:*lisp-app* nil)
      status)))
