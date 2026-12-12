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

(defun %ensure-gtk4-package ()
  (or (find-package :gtk4)
      (make-package :gtk4 :use '())))

(defun %install-gtk4-namespace (gtk-ns)
  (let* ((pkg (%ensure-gtk4-package))
         (ns-sym (intern "*NS*" pkg)))
    (export ns-sym pkg)
    (proclaim `(special ,ns-sym))
    (setf (symbol-value ns-sym) gtk-ns)
    pkg))

(defun %gtk4-ns-value ()
  (let* ((pkg (or (find-package :gtk4)
                  (error "GTK4 package is not loaded yet")))
         (ns-sym (find-symbol "*NS*" pkg)))
    (unless (and ns-sym (boundp ns-sym))
      (error "GTK4:*NS* is not bound yet"))
    (symbol-value ns-sym)))

(defun %gir-sym (pkg-name sym-name)
  (let* ((pkg (or (find-package pkg-name)
                  (error "~A package is not loaded yet" pkg-name)))
         (sym (or (find-symbol (string sym-name) pkg)
                  (error "~A:~A is not defined yet" pkg-name sym-name))))
    sym))

(defun %kebab->pascal (str)
  (with-output-to-string (out)
    (let ((capitalize-next t))
      (loop for ch across str
            do (cond
                 ((char= ch #\-)
                  (setf capitalize-next t))
                 (capitalize-next
                  (write-char (char-upcase ch) out)
                  (setf capitalize-next nil))
                 (t
                  (write-char (char-downcase ch) out)))))))

(defun %kebab->snake (str)
  (substitute #\_ #\- (string-downcase str)))

(defun %strip-type-prefix (trimmed)
  (let ((prefixes '("APPLICATION-WINDOW-"
                    "DRAWING-AREA-"
                    "GESTURE-SINGLE-"
                    "FILE-DIALOG-"
                    "ABOUT-DIALOG-"
                    "APPLICATION-"
                    "WIDGET-"
                    "WINDOW-"
                    "BOX-"
                    "ROOT-")))
    (or (loop for pfx in prefixes
              when (and (> (length trimmed) (length pfx))
                        (string= pfx trimmed :end2 (length pfx)))
                return (subseq trimmed (length pfx)))
        trimmed)))

(defun %strip-prefix-and-p (upper)
  (let* ((trimmed (if (and (> (length upper) 2)
                           (char= (char upper (- (length upper) 2)) #\-)
                           (char= (char upper (1- (length upper))) #\P))
                      (subseq upper 0 (- (length upper) 2))
                      upper))
         (short-name (%strip-type-prefix trimmed)))
    (values trimmed
            (%kebab->snake trimmed)
            (%kebab->snake short-name))))

(defun %candidate-member-names (upper)
  (multiple-value-bind (trimmed snake-full snake-short)
      (%strip-prefix-and-p upper)
    (let ((get-snake (concatenate 'string "get_" snake-short))
          (set-snake (concatenate 'string "set_" snake-short)))
      (remove-duplicates
       (list snake-full snake-short get-snake set-snake
             (string-downcase trimmed)
             (%kebab->snake (%strip-type-prefix trimmed)))
       :test #'string=))))

(defun %try-nget (target &rest path)
  (handler-case
      (apply (find-symbol "NGET" :gir) target path)
    (error () nil)))

(defun %resolve-gtk4-callable (ns name &optional first-arg)
  "Return (values fn instance-method-p) for NAME in NS or on FIRST-ARG."
  (let ((upper (string-upcase (string name))))
    (cond
      ((and (> (length upper) 5)
            (string= "MAKE-" upper :end2 5))
       (let* ((cls-name (%kebab->pascal (subseq upper 5)))
              (ctor (%try-nget ns cls-name "new")))
         (if ctor
             (values ctor nil)
             (error "GTK4 constructor ~A not found in namespace" name))))
      ((%try-nget ns upper)
       => (lambda (fn) (values fn nil)))
      ((and first-arg
            (typep first-arg '(or gir::object-instance gir::struct-instance)))
       (loop for cand in (%candidate-member-names upper)
             for member = (%try-nget first-arg cand)
             when (functionp member)
               return (values member t)
             finally
               (error "GTK4 callable ~A not found in namespace" name)))
      (t
       (error "GTK4 callable ~A not found in namespace" name)))))

(defun %normalize-gtk4-call-args (name args)
  (cond
    ((and (string= name "MAKE-APPLICATION-WINDOW")
          (= (length args) 2)
          (eq (first args) :application))
     (list (second args)))
    ((and (string= name "MAKE-BOX")
          (some #'keywordp args))
     (let* ((orientation (if (getf args :orientation)
                             (getf args :orientation)
                             :vertical))
            (spacing (or (getf args :spacing) 0)))
       (list orientation spacing)))
    (t args)))

(defun %gir-call (pkg-name fn-name &rest args)
  (let ((name (string-upcase (string fn-name))))
    (cond
      ((and (eql pkg-name :gtk4) (string= name "CONNECT"))
       (apply #'gir:connect args))
      ((eql pkg-name :gtk4)
       (let* ((ns (%gtk4-ns-value))
              (call-args (%normalize-gtk4-call-args name args)))
         (multiple-value-bind (fn instance-method-p)
             (%resolve-gtk4-callable ns name (first call-args))
           (apply fn (if instance-method-p (rest call-args) call-args)))))
      (t
       (apply (symbol-function (%gir-sym pkg-name fn-name)) args)))))

(defun %try-set-gir-property (target prop-name value)
  (let ((kw (intern (string-upcase (string prop-name)) :keyword)))
    (handler-case
        (progn
          (setf (gir:property target kw) value)
          (values t value))
      (error () (values nil nil)))))

(defun %gir-setf (pkg-name fn-name value &rest args)
  (if (eql pkg-name :gtk4)
      (let* ((ns (%gtk4-ns-value))
             (name (string-upcase (string fn-name)))
             (target (first args))
             (rest-args (rest args)))
        (multiple-value-bind (_trimmed snake-full snake-short)
            (%strip-prefix-and-p name)
          (declare (ignore _trimmed))
          (if (and target
                   (typep target '(or gir::object-instance gir::struct-instance)))
              (let ((set-method (or (%try-nget target (concatenate 'string "set_" snake-short))
                                    (%try-nget target (concatenate 'string "set_" snake-full)))))
                (cond
                  ((functionp set-method)
                   (let ((val-args (if (and (member snake-short '("default_size" "draw_func")
                                                    :test #'string=)
                                            (listp value))
                                       value
                                       (list value))))
                     (apply set-method (append rest-args val-args))))
                  ((nth-value 0 (%try-set-gir-property target snake-short value))
                   value)
                  ((nth-value 0 (%try-set-gir-property target snake-full value))
                   value)
                  (t
                   (warn "Ignoring unsupported GTK4 property or method ~A on ~S" name target)
                   value)))
              (let ((ns-setter (%try-nget ns name)))
                (if (functionp ns-setter)
                    (apply ns-setter (append args (list value)))
                    (error "Unable to set GTK4 ~A" name))))))
      (apply (fdefinition `(setf ,(%gir-sym pkg-name fn-name))) value args)))

(defun %resolve-gtk4-enum-or-const (ns upper)
  (let ((stripped (string-trim "+" upper)))
    (cond
      ((%try-nget ns upper) => #'identity)
      ((%try-nget ns stripped) => #'identity)
      ((string= stripped "ORIENTATION-VERTICAL")
       (let ((enum-cls (%try-nget ns "Orientation")))
         (and enum-cls (%try-nget enum-cls :vertical))))
      ((string= stripped "ORIENTATION-HORIZONTAL")
       (let ((enum-cls (%try-nget ns "Orientation")))
         (and enum-cls (%try-nget enum-cls :horizontal))))
      ((string= stripped "EVENT-CONTROLLER-SCROLL-FLAGS-VERTICAL")
       (let ((flags-cls (%try-nget ns "EventControllerScrollFlags")))
         (and flags-cls (%try-nget flags-cls :vertical))))
      (t nil))))

(defun %gir-val (pkg-name sym-name)
  (if (eql pkg-name :gtk4)
      (let* ((ns (%gtk4-ns-value))
             (upper (string-upcase (string sym-name))))
        (or (%resolve-gtk4-enum-or-const ns upper)
            (error "GTK4 value ~A not found in namespace" sym-name)))
      (let ((sym (%gir-sym pkg-name sym-name)))
        (unless (boundp sym)
          (error "~A:~A is unbound" pkg-name sym-name))
        (symbol-value sym))))

(defun %gir-class (pkg-name cls-name)
  (if (eql pkg-name :gtk4)
      (let ((ns (%gtk4-ns-value)))
        (funcall (find-symbol "NGET" :gir) ns (string cls-name)))
      (let* ((sym (%gir-sym pkg-name cls-name))
             (cls (find-class sym nil)))
        (or cls (error "~A:~A is not a class" pkg-name cls-name)))))

(defun %active-gtk-window ()
  (let ((app (and gui-app:*lisp-app* (%gir-call :gui-app "GTK4-APP" gui-app:*lisp-app*))))
    (and app (%gir-call :gtk4 "APPLICATION-ACTIVE-WINDOW" app))))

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
                     (%gir-call :gobj "POINTER-OBJECT"
                                raw-win
                                (%gir-class :gtk4 "APPLICATION-WINDOW")))
                    (t raw-win)))
         (display (and win (%gir-call :gtk4 "WIDGET-DISPLAY" win))))
    (when display
      (%gir-call :gdk "DISPLAY-CLIPBOARD" display))))

(defun clipboard-set-text (text)
  (check-type text string)
  (let ((cb (%active-gtk-clipboard)))
    (when cb
      (let* ((string-gtype (%g-type-from-name "gchararray"))
             (gv (gir::make-gvalue string-gtype)))
        (unwind-protect
             (progn
               (gir::gvalue-set gv text)
               (%gir-call :gdk "CLIPBOARD-SET" cb gv))
          (gir::gvalue-free gv))))
    text))

(cffi:defcallback %clipboard-read-text-cb :void ((source-object :pointer)
                                                (res :pointer)
                                                (user-data :pointer))
  (let* ((id (cffi:pointer-address user-data))
         (fn (%pop-clipboard-callback id)))
    (when fn
      (handler-case
          (let* ((cb (%gir-call :gobj "POINTER-OBJECT"
                                source-object
                                (%gir-class :gdk "CLIPBOARD")))
                 (result (%gir-call :gobj "POINTER-OBJECT"
                                    res
                                    (%gir-class :gio "ASYNC-RESULT")))
                 (text (%gir-call :gdk "CLIPBOARD-READ-TEXT-FINISH" cb result)))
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
          (%gir-call :gdk "CLIPBOARD-READ-TEXT-ASYNC"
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
  (let* ((dialog (%gir-call :gobj "POINTER-OBJECT"
                              source-object
                              (%gir-class :gtk4 "FILE-DIALOG")))
         (result (%gir-call :gobj "POINTER-OBJECT"
                            res
                            (%gir-class :gio "ASYNC-RESULT"))))
    (handler-case
        (let ((file (%gir-call :gtk4 "FILE-DIALOG-SAVE-FINISH" dialog result)))
          (format *debug-io* "~&[gui-window-gtk] Selected ~S~%"
                  (%gir-call :gio "FILE-URI" file))
          (when (and gui-app:*client* (gui-app:client-save-file gui-app:*client*))
            (funcall (gui-app:client-save-file gui-app:*client*)
                     (selected-value (%gir-call :gio "FILE-URI" file)))))
      (error (se)
        (format *debug-io* "~&[gui-window-gtk] We had error ~S~%" se)
        (when (and gui-app:*client* (gui-app:client-cancel-save gui-app:*client*))
          (funcall (gui-app:client-cancel-save gui-app:*client*) (closed-value)))))))

(defun present-file-save-dialog (&key title initial-folder initial-file)
  (format *debug-io* "~&[gui-window-gtk] Running save dialog title ~S, folder ~S, file ~S~%"
          title initial-folder initial-file)
  (let ((file-dialog (%gir-call :gtk4 "MAKE-FILE-DIALOG")))
    (when title
      (setf (gir:property file-dialog 'title) title))
    (when initial-file
      (setf (gir:property file-dialog 'initial-file)
            (%gir-call :gio "FILE-NEW-FOR-PATH" initial-file)))
    (when initial-folder
      (setf (gir:property file-dialog 'initial-folder)
            (%gir-call :gio "FILE-NEW-FOR-PATH" initial-folder)))
    (%gir-call :gtk4 "FILE-DIALOG-SAVE"
               file-dialog
               (or (%active-gtk-window) (cffi:null-pointer))
               (cffi:null-pointer)
               (cffi:callback %save-func)
               (cffi:null-pointer))))

(cffi:defcallback %open-func :void ((source-object :pointer)
                                    (res :pointer)
                                    (data :pointer))
  (declare (ignore data))
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open callback~%")
  (let* ((dialog (%gir-call :gobj "POINTER-OBJECT"
                              source-object
                              (%gir-class :gtk4 "FILE-DIALOG")))
         (result (%gir-call :gobj "POINTER-OBJECT"
                            res
                            (%gir-class :gio "ASYNC-RESULT"))))
    (handler-case
        (let ((file (%gir-call :gtk4 "FILE-DIALOG-OPEN-FINISH" dialog result)))
          (format *debug-io* "~&[gui-window-gtk] Result of file ~S~%"
                  (%gir-call :gio "FILE-URI" file))
          (when (and gui-app:*client* (gui-app:client-open-file gui-app:*client*))
            (funcall (gui-app:client-open-file gui-app:*client*)
                     (selected-value (%gir-call :gio "FILE-URI" file)))))
      (error (se)
        (declare (ignore se))
        (when (and gui-app:*client* (gui-app:client-cancel-open gui-app:*client*))
          (funcall (gui-app:client-cancel-open gui-app:*client*) (closed-value)))))))

(defun present-file-open-dialog (&key title initial-folder)
  (format *debug-io* "~&[gui-window-gtk] Running file dialog open~%")
  (let ((file-dialog (%gir-call :gtk4 "MAKE-FILE-DIALOG")))
    (when title
      (setf (gir:property file-dialog 'title) title))
    (when initial-folder
      (setf (gir:property file-dialog 'initial-folder)
            (%gir-call :gio "FILE-NEW-FOR-PATH" initial-folder)))
    (%gir-call :gtk4 "FILE-DIALOG-OPEN"
               file-dialog
               (or (%active-gtk-window) (cffi:null-pointer))
               (cffi:null-pointer)
               (cffi:callback %open-func)
               (cffi:null-pointer))))

(defun present-about-dialog (data)
  (let ((dialog (about-dialog data))
        (active-win (%active-gtk-window)))
    (%gir-setf :gtk4 "WINDOW-MODAL-P" t dialog)
    (when active-win
      (%gir-setf :gtk4 "WINDOW-TRANSIENT-FOR" active-win dialog))
    (%gir-call :gtk4 "WINDOW-PRESENT" dialog)))

(defun about-dialog (data)
  (format *debug-io* "~&[gui-window-gtk] Called about dialog~%")
  (let ((dialog (%gir-call :gtk4 "MAKE-ABOUT-DIALOG")))
    (%gir-setf :gtk4 "ABOUT-DIALOG-AUTHORS" (getf data :authors) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-WEBSITE" (getf data :website) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-PROGRAM-NAME" (getf data :program-name) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-COMMENTS" (getf data :comments) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-LICENSE" (getf data :license) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-SYSTEM-INFORMATION" (getf data :system-information) dialog)
    (%gir-setf :gtk4 "ABOUT-DIALOG-LOGO-ICON-NAME" (getf data :logo-icon-name) dialog)
    (values dialog)))

;; =========================== closing everything ==============================
(defun close-all-windows-and-quit ()
  (let ((app (and gui-app:*lisp-app* (%gir-call :gui-app "GTK4-APP" gui-app:*lisp-app*))))
    (when app
      (loop for aw = (%gir-call :gtk4 "APPLICATION-ACTIVE-WINDOW" app)
            until (null aw)
            do (%gir-call :gtk4 "WINDOW-CLOSE" aw)))))

;; ============================== app windows ==================================
(defun app-windows ()
  (when (and gui-app:*lisp-app* (%gir-call :gui-app "GTK4-APP" gui-app:*lisp-app*))
    (let ((app-windows (%gir-call :gtk4 "APPLICATION-WINDOWS"
                                  (%gir-call :gui-app "GTK4-APP" gui-app:*lisp-app*))))
      (loop for pos from 0 below (%gir-call :glib "GLIST-LENGTH" app-windows)
            collect (%gir-call :glib "GLIST-NTH" app-windows pos)))))

;; ============================ key event translation ==========================
(defun translate-key-args (args)
  (destructuring-bind (keyval keycode keymods) args
    (list
     (format nil "~A"
             (let ((unicode (%gir-call :gdk "KEYVAL-TO-UNICODE" keyval)))
               (if (or (zerop unicode)
                       (member keyval
                               (list (%gir-val :gdk "+KEY-ESCAPE+")
                                     (%gir-val :gdk "+KEY-BACKSPACE+")
                                     (%gir-val :gdk "+KEY-DELETE+"))))
                   ""
                   (code-char unicode))))
     (%gir-call :gdk "KEYVAL-NAME" keyval)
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

(defun window-events (window lisp-window)
  (let ((key-controller   (%gir-call :gtk4 "MAKE-EVENT-CONTROLLER-KEY"))
        (focus-controller (%gir-call :gtk4 "MAKE-EVENT-CONTROLLER-FOCUS")))

    (%gir-call :gtk4 "WIDGET-ADD-CONTROLLER" window key-controller)
    (%gir-call :gtk4 "WIDGET-ADD-CONTROLLER" window focus-controller)

    (%gir-call :gtk4 "CONNECT" key-controller "key-pressed"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (%set-current-focus lisp-window)
                 (apply #'gui-events:de-key-pressed
                        (cons lisp-window (translate-key-args args)))))

    (%gir-call :gtk4 "CONNECT" key-controller "key-released"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (apply #'gui-events:de-key-released
                        (cons lisp-window (translate-key-args args)))))

    (%gir-call :gtk4 "CONNECT" focus-controller "enter"
               (lambda (e &rest args)
                 (declare (ignore e args))
                 (%set-current-focus lisp-window)
                 (gui-events:de-focus-enter lisp-window)))

    (%gir-call :gtk4 "CONNECT" focus-controller "leave"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (window-focus-left lisp-window))))

  (%gir-call :glib "TIMEOUT-ADD" *timeout-period*
             (lambda (&rest args)
               (declare (ignore args))
               (gui-events:de-timeout lisp-window)
               (%gir-val :glib "+SOURCE-CONTINUE+")))

  (%gir-call :gtk4 "CONNECT" window "close-request"
             (lambda (widget &rest args)
               (declare (ignore widget args))
               (when gui-app:*lisp-app*
                 (gui-app:window-remove gui-app:*lisp-app* window))
               (%gir-call :gtk4 "WINDOW-CLOSE" window))))

(defun canvas-events (canvas lisp-window)
  (let ((motion-controller (%gir-call :gtk4 "MAKE-EVENT-CONTROLLER-MOTION")))
    (%gir-call :gtk4 "WIDGET-ADD-CONTROLLER" canvas motion-controller)
    (%gir-call :gtk4 "CONNECT" motion-controller "motion"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (apply #'%note-motion (cons lisp-window args))))
    (%gir-call :gtk4 "CONNECT" motion-controller "enter"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (apply #'%note-motion-enter (cons lisp-window args))))
    (%gir-call :gtk4 "CONNECT" motion-controller "leave"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (%note-motion-leave lisp-window))))

  (let ((scroll-controller (%gir-call :gtk4 "MAKE-EVENT-CONTROLLER-SCROLL"
                                      :flags (%gir-val :gtk4 "+EVENT-CONTROLLER-SCROLL-FLAGS-VERTICAL+"))))
    (%gir-call :gtk4 "WIDGET-ADD-CONTROLLER" canvas scroll-controller)
    (%gir-call :gtk4 "CONNECT" scroll-controller "scroll"
               (lambda (e &rest args)
                 (declare (ignore e))
                 (apply #'gui-events:de-scroll (cons lisp-window args)))))

  (let ((gesture-click-controller (%gir-call :gtk4 "MAKE-GESTURE-CLICK"))
        (click-fn (lambda (event args click-fn)
                    (let ((current-button (%gir-call :gtk4 "GESTURE-SINGLE-CURRENT-BUTTON" event)))
                      (funcall click-fn
                               lisp-window
                               current-button
                               (nth 1 args)
                               (nth 2 args))))))
    (%gir-setf :gtk4 "GESTURE-SINGLE-BUTTON" 0 gesture-click-controller)
    (%gir-call :gtk4 "WIDGET-ADD-CONTROLLER" canvas gesture-click-controller)

    (%gir-call :gtk4 "CONNECT" gesture-click-controller "pressed"
               (lambda (event &rest args)
                 (funcall click-fn event args #'%note-button-pressed)))
    (%gir-call :gtk4 "CONNECT" gesture-click-controller "released"
               (lambda (event &rest args)
                 (funcall click-fn event args #'%note-button-released))))

  (%gir-call :gtk4 "CONNECT" canvas "notify"
             (lambda (widget &rest args)
               (declare (ignore widget args))))

  (%gir-call :gtk4 "CONNECT" canvas "resize"
             (lambda (widget &rest args)
               (declare (ignore widget))
               (gui-events:de-resize lisp-window (first args) (second args)))))

(defun new-window-for-app (app window-title window-menu-fn lisp-window)
  (let ((window (%gir-call :gtk4 "MAKE-APPLICATION-WINDOW" :application app))
        (menu (when (and gui-app:*client* window-menu-fn)
                (funcall window-menu-fn app lisp-window))))
    (%gir-call :gtk4 "APPLICATION-ADD-WINDOW" app window)

    (when menu
      (%gir-setf :gtk4 "WINDOW-HANDLE-MENUBAR-ACCEL-P" nil window)
      (unless (%gir-call :gtk4 "APPLICATION-MENUBAR" app)
        (%gir-setf :gtk4 "APPLICATION-MENUBAR" menu app))
      (%gir-setf :gtk4 "APPLICATION-WINDOW-SHOW-MENUBAR-P" t window)
      (setf (gui-window:gir-menu-bar lisp-window) menu))

    (%gir-setf :gtk4 "WINDOW-TITLE" window-title window)
    (%gir-setf :gtk4 "WINDOW-DEFAULT-SIZE"
               (list *initial-window-width* *initial-window-height*)
               window)

    (let ((box (%gir-call :gtk4 "MAKE-BOX"
                          :orientation (%gir-val :gtk4 "+ORIENTATION-VERTICAL+")
                          :spacing 0)))
      (let ((canvas (%gir-call :gtk4 "MAKE-DRAWING-AREA")))
        (%gir-setf :gtk4 "WIDGET-VEXPAND-P" t canvas)
        (%gir-setf :gtk4 "DRAWING-AREA-DRAW-FUNC"
                   (list (cffi:callback gui-drawing:%draw-func)
                         (cffi:null-pointer)
                         (cffi:null-pointer))
                   canvas)
        (canvas-events canvas lisp-window)
        (%gir-call :gtk4 "WIDGET-GRAB-FOCUS" canvas)
        (%gir-call :gtk4 "BOX-APPEND" box canvas)
        (setf (gui-window:gir-canvas lisp-window) canvas))
      (%gir-setf :gtk4 "WINDOW-CHILD" box window))

    (window-events window lisp-window)

    (format *debug-io* "~&[gui-window-gtk] Actions defined for app ~A~%"
            (%gir-call :gio "ACTION-GROUP-LIST-ACTIONS" app))

    (%gir-call :gtk4 "WINDOW-PRESENT" window)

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
  (let ((gtk4-app (and gui-app:*lisp-app* (%gir-call :gui-app "GTK4-APP" gui-app:*lisp-app*))))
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
  (%gir-call :gtk4 "CONNECT" app "activate"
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
  (let* ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir)))
         (gtk (funcall req "Gtk" "4.0"))
         (gio (funcall req "Gio" "2.0"))
         (flags (funcall (gir:nget gio "ApplicationFlags") :flags-none))
         (app (funcall (gir:nget gtk "Application" "new")
                       "org.bigos.gtk4-example.better-menu"
                       flags)))
    (%install-gtk4-namespace gtk)
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app app))
    (window-creation-from-main app *initial-title*
                               (and gui-app:*client* (gui-app:client-menu-bar gui-app:*client*))
                               lisp-window)

    (let ((status (funcall (gir:nget app "run") nil)))
      (funcall (gir:nget app "unref"))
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
