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
   #:%draw-func
   #:clipboard-set-text
   #:clipboard-read-text
   #:close-all-windows-and-quit
   #:present-about-dialog
   #:present-file-open-dialog
   #:present-file-save-dialog
   #:redraw-canvas-real
   #:set-cursor-by-name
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

;;; ============================ mouse cursor ==================================
(defun set-cursor-by-name (lisp-window name)
  (let ((canvas (gui-window:gir-canvas lisp-window)))
    (when canvas
      (gir:invoke (canvas 'set-cursor-from-name) name))))

;;; ========================== redraw on a real window =========================
;;; Called by GUI-WINDOW:REDRAW-CANVAS via UIOP:SYMBOL-CALL when the window
;;; has a real GIR window. All GTK4 references live here, in the gtk4 layer,
;;; instead of in gui-window.lisp (which belongs to clops-gui/core).
(defun redraw-canvas-real (window rects)
  "Queue a draw of WINDOW's canvas, exposing RECTS as active damage during the
draw pass. RECTS may be NIL, which means a full redraw."
  (let* ((lisp-window window)
         (gir-win (gui-window:gir-window lisp-window))
         (canvas (or (gui-window:gir-canvas lisp-window)
                     (and gir-win
                          (serapeum:~> gir-win
                                       gtk4:widget-first-child
                                       gtk4:widget-first-child))))
         (prev-active (gui-window:active-damage-rects lisp-window)))
    (when canvas
      (unwind-protect
           (progn
             (when rects
               (setf (gui-window:active-damage-rects lisp-window) rects))
             (gtk4:widget-queue-draw canvas))
        (setf (gui-window:active-damage-rects lisp-window) prev-active)))))

;;; ============================== steal focus =================================
;;; Moved from GUI-WINDOW. Focusing a real GTK window's canvas only makes
;;; sense in the gtk4 layer; clops-gui/core has no need for it. Only real GIR
;;; windows are touched: a keyword GIR-WINDOW (simulated testing) or NIL is
;;; a no-op, so callers do not have to guard against the testing environment.
(defmethod gui-window:steal-focus ((lisp-window gui-window:lisp-window))
  (let ((win (gui-window:gir-window lisp-window)))
    (when (and win (not (keywordp win)) (not (null win)))
      (let ((canvas (or (gui-window:gir-canvas lisp-window)
                        (serapeum:~> win
                                     gtk4:widget-first-child
                                     gtk4:widget-first-child))))
        (setf (gtk4:root-focus win) nil)
        (if canvas
            (progn
              (unless (gtk4:widget-focusable-p canvas)
                (setf (gtk4:widget-focusable-p canvas) t))
              (gtk4:widget-grab-focus canvas))
            (setf (gtk4:root-focus win) win))))))

;;; ================================ window keys ===============================
;;; Moved from GUI-WINDOW. The GIR method uses CFFI and GIR internals, both
;;; gtk4-layer. The SYMBOL and LISP-WINDOW methods stay in core.
(defmethod gui-app:window-hkey ((window gir::object-instance))
  (cffi:pointer-address (gir::this-of window)))

;;; ============================== drawing callback ============================
;;; Moved from GUI-DRAWING. %DRAW-FUNC is a CFFI callback wired into GTK's
;;; draw-func slot; it has no meaning outside the gtk4 layer. Moving it here
;;; removes CFFI and GIR references from clops-gui/core.
(cffi:defcallback %draw-func :void ((area :pointer)
                                    (cr :pointer)
                                    (width :int)
                                    (height :int)
                                    (data :pointer))
  (declare (ignore data))

  ;; create context
  (setf cairo:*context* (make-instance 'cairo:context
                                       :pointer cr
                                       :width width
                                       :height height
                                       :pixel-based-p nil))

  ;; call actual drawing - on the context's gtk4 canvas surface
  (let* ((drawing-area (gir:build-object-ptr (gir:nget gtk4:*ns* "DrawingArea") area))
         (root-window (gtk4:widget-root drawing-area))
         (lisp-window (and gui-app:*lisp-app*
                           root-window
                           (gui-app:window-get gui-app:*lisp-app* root-window)))
         ;; When a LISP-WINDOW is present its ACTIVE-DAMAGE-RECTS slot is
         ;; authoritative; '() means full redraw and must not fall through
         ;; to *LAST-DAMAGE-RECTS* from a previous pass.
         (gui-drawing:*last-damage-rects*
           (if lisp-window
               (uiop:symbol-call :gui-window :active-damage-rects lisp-window)
               gui-drawing:*last-damage-rects*)))
    (when (and gui-app:*client* (gui-app:client-draw gui-app:*client*) lisp-window)
      (funcall (gui-app:client-draw gui-app:*client*) lisp-window))))

;;; =========================== clipboard =======================================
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

;;; =========================== dialogs =========================================
(defun selected-value (selected-file-path) (cons :selected selected-file-path))
(defun closed-value ()                     (cons :cancelled nil))

(defun %finish-file-dialog-selection (file on-select on-cancel)
  (if file
      (let ((uri (gio:file-uri file)))
        (format *debug-io* "~&[gui-window-gtk] Selected ~S~%" uri)
        (when on-select
          (funcall on-select (selected-value uri))))
      (when on-cancel
        (funcall on-cancel (closed-value)))))

(cffi:defcallback %save-func :void ((source-object :pointer)
                                    (res :pointer)
                                    (data :pointer))
  (declare (ignore data))
  (format *debug-io* "~&[gui-window-gtk] Running file dialog save callback~%")
  (let* ((dialog (gobj:pointer-object source-object 'gtk4:file-dialog))
         (result (gobj:pointer-object res 'gio:async-result))
         (on-select (and gui-app:*client* (gui-app:client-save-file gui-app:*client*)))
         (on-cancel (and gui-app:*client* (gui-app:client-cancel-save gui-app:*client*))))
    (handler-case
        (let ((file (gtk4:file-dialog-save-finish dialog result)))
          (%finish-file-dialog-selection file on-select on-cancel))
      (error (se)
        (format *debug-io* "~&[gui-window-gtk] We had error ~S~%" se)
        (when on-cancel
          (funcall on-cancel (closed-value)))))))

(cffi:defcallback %open-func :void ((source-object :pointer)
                                    (res :pointer)
                                    (data :pointer))
  (declare (ignore data))
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open callback~%")
  (let* ((dialog (gobj:pointer-object source-object 'gtk4:file-dialog))
         (result (gobj:pointer-object res 'gio:async-result))
         (on-select (and gui-app:*client* (gui-app:client-open-file gui-app:*client*)))
         (on-cancel (and gui-app:*client* (gui-app:client-cancel-open gui-app:*client*))))
    (handler-case
        (let ((file (gtk4:file-dialog-open-finish dialog result)))
          (%finish-file-dialog-selection file on-select on-cancel))
      (error (se)
        (declare (ignore se))
        (when on-cancel
          (funcall on-cancel (closed-value)))))))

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

;;; =========================== closing everything ==============================
(defun close-all-windows-and-quit ()
  (let ((app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))))
    (when app
      (loop for aw = (gtk4:application-active-window app)
            until (null aw)
            do (gtk4:window-close aw)))))

;;; ============================== app windows ==================================
(defun app-windows ()
  (when (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))
    (let ((app-windows (gtk4:application-windows (gui-app:gtk4-app gui-app:*lisp-app*))))
      (loop for pos from 0 below (glib:glist-length app-windows)
            collect (glib:glist-nth app-windows pos)))))

;;; ============================ key event translation ==========================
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

;;; ============================ events =========================================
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
                      glib:+source-continue+))

  (gtk4:connect window "close-request"
                (lambda (widget &rest args)
                  (declare (ignore widget args))
                  (%handle-window-close-request window)
                  (gtk4:window-close window))))

(defun canvas-events (canvas lisp-window)
  (let ((motion-controller (gtk4:make-event-controller-motion)))
    (gtk4:widget-add-controller canvas motion-controller)
    (gtk4:connect motion-controller "motion"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'%note-motion (cons lisp-window args))))
    (gtk4:connect motion-controller "enter"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'%note-motion-enter (cons lisp-window args))))
    (gtk4:connect motion-controller "leave"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (%note-motion-leave lisp-window))))

  (let ((scroll-controller (gtk4:make-event-controller-scroll
                            :flags gtk4:+event-controller-scroll-flags-vertical+)))
    (gtk4:widget-add-controller canvas scroll-controller)
    (gtk4:connect scroll-controller "scroll"
                  (lambda (e &rest args)
                    (declare (ignore e))
                    (apply #'gui-events:de-scroll (cons lisp-window args)))))

  (let ((gesture-click-controller (gtk4:make-gesture-click))
        (click-fn (lambda (event args click-fn)
                    (let ((current-button (gtk4:gesture-single-current-button event)))
                      (funcall click-fn
                               lisp-window
                               current-button
                               (nth 1 args)
                               (nth 2 args))))))
    (setf (gtk4:gesture-single-button gesture-click-controller) 0)
    (gtk4:widget-add-controller canvas gesture-click-controller)

    (gtk4:connect gesture-click-controller "pressed"
                  (lambda (event &rest args)
                    (funcall click-fn event args #'%note-button-pressed)))
    (gtk4:connect gesture-click-controller "released"
                  (lambda (event &rest args)
                    (funcall click-fn event args #'%note-button-released))))

  (gtk4:connect canvas "notify"
                (lambda (widget &rest args)
                  (declare (ignore widget args))))

  (gtk4:connect canvas "resize"
                (lambda (widget &rest args)
                  (declare (ignore widget))
                  (gui-events:de-resize lisp-window (first args) (second args)))))

(defun new-window-for-app (app window-title window-menu-fn lisp-window)
  (let ((window (gtk4:make-application-window :application app))
        (menu (when (and gui-app:*client* window-menu-fn)
                (funcall window-menu-fn app lisp-window))))
    (gtk4:application-add-window app window)

    (when menu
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
              (gtk4:widget-focusable-p canvas) t
              (gtk4:drawing-area-draw-func canvas)
              (list (cffi:callback %draw-func)
                    (cffi:null-pointer)
                    (cffi:null-pointer)))
        (canvas-events canvas lisp-window)
        (gtk4:widget-grab-focus canvas)
        (gtk4:box-append box canvas)
        (setf (gui-window:gir-canvas lisp-window) canvas))
      (setf (gtk4:window-child window) box))

    (window-events window lisp-window)

    (format *debug-io* "~&[gui-window-gtk] Actions defined for app ~A~%"
            (gio:action-group-list-actions app))

    (gtk4:window-present window)
    (gui-window:steal-focus lisp-window)

    window))

(defun window-activation-and-connection (lisp-app gtk4-app window-title window-menu-fn lisp-window)
  (if gtk4-app
      (let ((new-gtk4-window (new-window-for-app gtk4-app window-title window-menu-fn lisp-window)))
        (setf (gui-window:gir-window lisp-window) new-gtk4-window)
        (setf (gethash (gui-app:window-hkey new-gtk4-window) (gui-app:windows lisp-app)) lisp-window))
      (let ((new-sim-window window-title))
        (setf (gui-window:gir-window lisp-window) new-sim-window)
        (setf (gethash (gui-app:window-hkey new-sim-window) (gui-app:windows lisp-app)) lisp-window))))

(defun window-creation-from-simulation (window-title lisp-window)
  (assert (symbolp window-title))
  (let ((new-window (window-activation-and-connection
                     gui-app:*lisp-app*
                     nil
                     window-title
                     nil
                     lisp-window)))
    (setf (gui-app:current-focus gui-app:*lisp-app*) new-window)
    new-window))

(defun window-creation-from-menu (window-title &optional window-menu-fn lisp-window)
  (let ((gtk4-app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*))))
    (unless (or gtk4-app (keywordp window-title) (null window-title))
      (error "Simulated menu window title must be a keyword or NIL, got ~S" window-title))
    (let ((new-window (window-activation-and-connection
                       gui-app:*lisp-app*
                       gtk4-app
                       window-title
                       window-menu-fn
                       lisp-window)))
      (setf (gui-app:current-focus gui-app:*lisp-app*) (or lisp-window new-window))
      new-window)))

(defun window-creation-from-main (app window-title &optional window-menu-fn lisp-window)
  (gtk4:connect app "activate"
                (lambda (app)
                  (let ((new-window (window-activation-and-connection
                                     gui-app:*lisp-app*
                                     app
                                     window-title
                                     window-menu-fn
                                     lisp-window)))
                    (setf (gui-app:current-focus gui-app:*lisp-app*) (or lisp-window new-window))
                    new-window))))

(defun window-main (lisp-window)
  (let ((app (gtk4:make-application :application-id "org.bigos.gtk4-example.better-menu"
                                    :flags gio:+application-flags-flags-none+)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app app))
    (window-creation-from-main app *initial-title*
                               (and gui-app:*client* (gui-app:client-menu-bar gui-app:*client*))
                               lisp-window)

    (let ((status (gtk4:application-run app nil)))
      (gobj:object-unref app)
      (setf gui-app:*lisp-app* nil)
      status)))

(defun window-main-async (lisp-window)
  "Run WINDOW-MAIN in a background thread so the REPL remains responsive."
  (let ((dbg *debug-io*))
    (bt:make-thread
     (lambda ()
       (let ((*debug-io* dbg))
         (window-main lisp-window)))
     :name "clops-gtk4-main")))
