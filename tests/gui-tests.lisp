(in-package #:clops-gui-tests)

(in-suite clops-gui-gui-suite)

(test test-equality
      "Ensure 2 and 2 is 4"
      (is (= (+ 2 2) 4)))

(defmacro with-fresh-gui-state ((&key client) &body body)
  `(let ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (gui-app:*client* ,client)
         (gui-drawing:*last-damage-rects* nil))
     ,@body))

(test window-creation-from-simulation-registers-and-focuses
  "WINDOW-CREATION-FROM-SIMULATION registers a simulated window and sets current focus."
  (with-fresh-gui-state ()
    (let* ((win (make-instance 'gui-window:lisp-window))
           (key (gui-window-gtk:window-creation-from-simulation :sim-main win)))
      (is (eq win key))
      (is (eql :sim-main (gui-window:gir-window win)))
      (is (eq win (gui-app:window-get gui-app:*lisp-app* :sim-main)))
      (is (eq key (gui-app:current-focus gui-app:*lisp-app*)))
      (is-true (gui-app:current-focus-window gui-app:*lisp-app* win)))))

(test window-creation-from-menu-simulation-validation-and-focus
  "WINDOW-CREATION-FROM-MENU accepts keywords/NIL in simulation mode and rejects invalid titles."
  (with-fresh-gui-state ()
    (let ((win (make-instance 'gui-window:lisp-window)))
      (signals error
        (gui-window-gtk:window-creation-from-menu "bad-title" nil win))
      (let ((key (gui-window-gtk:window-creation-from-menu :menu-win nil win)))
        (is (eq win key))
        (is (eq win (gui-app:window-get gui-app:*lisp-app* :menu-win)))
        (is (eq win (gui-app:current-focus gui-app:*lisp-app*)))))))

(test gtk-event-helpers-update-app-state-and-dispatch-events
  "Motion and button event helpers update *LISP-APP* state and forward events to *CLIENT*."
  (let ((events '()))
    (with-fresh-gui-state
        (:client (make-instance 'gui-app:client
                                :process-event (lambda (win ev args)
                                                 (push (list win ev args) events))))
      (let ((win (make-instance 'gui-window:lisp-window)))
        (gui-window-gtk:window-creation-from-simulation :evt-win win)

        (gui-window-gtk::%note-motion-enter win 12 34)
        (is (equal '(12 . 34) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
        (is-true (gui-app:current-motion-window-p gui-app:*lisp-app* win))

        (gui-window-gtk::%note-motion win 56 78)
        (is (equal '(56 . 78) (gui-app:mouse-coordinates gui-app:*lisp-app*)))

        (gui-window-gtk::%note-button-pressed win 1 56 78)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))

        (gui-window-gtk::%note-button-released win 1 56 78)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))

        (gui-window-gtk::%note-motion-leave win)
        (is (null (gui-app:mouse-coordinates gui-app:*lisp-app*)))

        (is (equal `((,win :motion-leave nil)
                     (,win :released (1 56 78))
                     (,win :pressed (1 56 78))
                     (,win :motion (56 78))
                     (,win :motion-enter (12 34)))
                   events))))))

(test gtk-focus-leave-and-close-request-cleanup-state
  "WINDOW-FOCUS-LEFT clears focus and held buttons; %HANDLE-WINDOW-CLOSE-REQUEST clears damage and unregisters the window."
  (let ((events '()))
    (with-fresh-gui-state
        (:client (make-instance 'gui-app:client
                                :process-event (lambda (win ev args)
                                                 (push (list win ev args) events))))
      (let ((win (make-instance 'gui-window:lisp-window)))
        (gui-window-gtk:window-creation-from-simulation :close-win win)
        (setf (gui-app:current-focus gui-app:*lisp-app*) win)
        (gui-app:mouse-button-pressed 1)
        (gui-window:note-damage win '(:x 1 :y 2 :w 10 :h 20))
        (setf (gui-window:active-damage-rects win) '((:x 3 :y 4 :w 5 :h 6)))

        (gui-window-gtk::window-focus-left win)
        (is (null (gui-app:current-focus gui-app:*lisp-app*)))
        (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
        (is (equal `((,win :focus-leave nil)) events))

        (gui-window-gtk::%handle-window-close-request :close-win)
        (is (null (gui-window:pending-damage win)))
        (is (null (gui-window:active-damage-rects win)))
        (is (null (gui-app:window-get gui-app:*lisp-app* :close-win)))))))

(test gtk-dialog-and-clipboard-helpers
  "Dialog helpers format selection/cancellation values and invoke *CLIENT* hooks; clipboard falls back cleanly."
  (let ((opened nil)
        (cancelled-open nil)
        (saved nil)
        (cancelled-save nil)
        (clipboard-text :unset))
    (with-fresh-gui-state
        (:client (make-instance 'gui-app:client
                                :open-file (lambda (v) (setf opened v))
                                :cancel-open (lambda (v) (setf cancelled-open v))
                                :save-file (lambda (v) (setf saved v))
                                :cancel-save (lambda (v) (setf cancelled-save v))))
      (is (equal '(:selected . "/tmp/a.txt")
                 (gui-window-gtk::selected-value "/tmp/a.txt")))
      (is (equal '(:cancelled . nil)
                 (gui-window-gtk::closed-value)))

      (gui-window-gtk::%finish-file-dialog-selection nil
                                                       (gui-app:client-open-file gui-app:*client*)
                                                       (gui-app:client-cancel-open gui-app:*client*))
      (is (equal '(:cancelled . nil) cancelled-open))
      (is (null opened))

      (gui-window-gtk::%finish-file-dialog-selection nil
                                                       (gui-app:client-save-file gui-app:*client*)
                                                       (gui-app:client-cancel-save gui-app:*client*))
      (is (equal '(:cancelled . nil) cancelled-save))
      (is (null saved))

      (gui-window-gtk:clipboard-read-text (lambda (txt) (setf clipboard-text txt)))
      (is (null clipboard-text)))))

(test gtk-translate-key-args-and-steal-focus-noop
      "TRANSLATE-KEY-ARGS translates character/special keys and filters :NUM-LOCK; STEAL-FOCUS no-ops on non-GIR windows."
      (is (equal '("a" "a" 38 (:shift))
                 (gui-window-gtk::translate-key-args (list (char-code #\a) 38 #b00010001))))
      (is (equal '("" "Escape" 9 nil)
                 (gui-window-gtk::translate-key-args (list gdk:+key-escape+ 9 0))))
      (let ((nil-win (make-instance 'gui-window:lisp-window :gir-window nil))
            (sim-win (make-instance 'gui-window:lisp-window :gir-window :sim-focus)))
        (is-true (progn (gui-window:steal-focus nil-win) t))
        (is-true (progn (gui-window:steal-focus sim-win) t))))

(test gtk-menu-building-and-invalid-item-error
      "BUILD-ITEMS, BUILD-MENU, PREPARE-SUBMENU, and PREPARE-SECTION build GIO menus and reject invalid items."
      (let* ((sub (gui-menu:prepare-submenu "Edit"))
             (sec (gui-menu:prepare-section "Actions" (gui-menu:build-items)))
             (menu (gui-menu:build-items sub sec)))
        (is (typep menu 'gio:menu))
        (signals error (gui-menu:build-items :not-a-menu-item))))

(test gtk-clipboard-set-without-display
      "CLIPBOARD-SET-TEXT returns TEXT cleanly when no active clipboard is available."
      (with-fresh-gui-state ()
        (is (string= "hello clipboard"
                     (gui-window-gtk:clipboard-set-text "hello clipboard")))))

(test gtk-app-windows-and-close-all-when-no-gtk-app
      "APP-WINDOWS returns NIL and CLOSE-ALL-WINDOWS-AND-QUIT is a safe no-op without a GTK4 app."
      (with-fresh-gui-state ()
        (is (null (gui-window-gtk::app-windows)))
        (is-true (progn (gui-window-gtk:close-all-windows-and-quit) t)))
      (let ((gui-app:*lisp-app* nil))
        (is (null (gui-window-gtk::app-windows)))
        (is-true (progn (gui-window-gtk:close-all-windows-and-quit) t))))

(test gtk-clipboard-callback-registry-roundtrip
      "Clipboard callback registry assigns unique IDs, pops registered callbacks once, and returns NIL afterward."
      (let ((gui-window-gtk::*%clipboard-read-callbacks* (make-hash-table :test #'eql))
            (gui-window-gtk::*%clipboard-read-counter* 0)
            (fn1 (constantly :first))
            (fn2 (constantly :second)))
        (let ((id1 (gui-window-gtk::%register-clipboard-callback fn1))
              (id2 (gui-window-gtk::%register-clipboard-callback fn2)))
          (is (/= id1 id2))
          (is (eq fn1 (gui-window-gtk::%pop-clipboard-callback id1)))
          (is (null (gui-window-gtk::%pop-clipboard-callback id1)))
          (is (eq fn2 (gui-window-gtk::%pop-clipboard-callback id2))))))

(test gtk-variant-bool-helper
      "%VARIANT-BOOL-P interprets truthy and falsy variant representations cleanly."
      (is-true (gui-menu::%variant-bool-p (glib:make-boolean-variant :value t)))
      (is-false (gui-menu::%variant-bool-p (glib:make-boolean-variant :value nil))))

(test gtk-window-damage-slots-and-note-damage
      "LISP-WINDOW records queued damage via NOTE-DAMAGE and preserves ACTIVE-DAMAGE-RECTS."
      (let ((win (make-instance 'gui-window:lisp-window
                                :active-damage-rects '((:x 5 :y 6 :w 7 :h 8)))))
        (is (null (gui-window:pending-damage win)))
        (gui-window:note-damage win '(:x 1 :y 2 :w 3 :h 4))
        (is (equal '((:x 1 :y 2 :w 3 :h 4))
                   (gui-window:pending-damage win)))
        (is (equal '((:x 5 :y 6 :w 7 :h 8))
                   (gui-window:active-damage-rects win)))))

(test gtk-app-window-lookup-and-close-unregisters
      "WINDOW-GET and CURRENT-FOCUS-WINDOW inspect registered windows, and %HANDLE-WINDOW-CLOSE-REQUEST unregisters them."
      (with-fresh-gui-state ()
        (let ((win (make-instance 'gui-window:lisp-window)))
          (is (null (gui-app:window-get gui-app:*lisp-app* :lookup-win)))
          (gui-window-gtk:window-creation-from-simulation :lookup-win win)
          (is (eq win (gui-app:window-get gui-app:*lisp-app* :lookup-win)))
          (is-true (gui-app:current-focus-window gui-app:*lisp-app* win))
          (gui-window-gtk::%handle-window-close-request :lookup-win)
          (is (null (gui-app:window-get gui-app:*lisp-app* :lookup-win))))))

(test gtk-mouse-button-tracking-on-lisp-app
      "MOUSE-BUTTON-PRESSED, MOUSE-BUTTON-HELD-P, and MOUSE-BUTTON-RELEASED track held buttons cleanly."
      (with-fresh-gui-state ()
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (gui-app:mouse-button-pressed 1)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 3))
        (gui-app:mouse-button-released 1)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))))

(test gtk-client-process-event-dispatch
  "CLIENT stores and invokes its PROCESS-EVENT callback with window, event, and args."
  (let* ((events '())
         (client (make-instance 'gui-app:client
                                :process-event (lambda (win ev args)
                                                 (push (list win ev args) events)))))
    (with-fresh-gui-state (:client client)
      (let ((win (make-instance 'gui-window:lisp-window :gir-window :key-win)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :key-pressed '("a" "a" 38 (:shift)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :key-released '("a" "a" 38 (:shift)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :modifiers-changed '((:control)))
        (is (equal `((,win :modifiers-changed ((:control)))
                     (,win :key-released ("a" "a" 38 (:shift)))
                     (,win :key-pressed ("a" "a" 38 (:shift))))
                   events))))))

(test gtk-fresh-gui-state-isolates-client-and-damage
      "WITH-FRESH-GUI-STATE isolates *CLIENT* bindings and resets damage state across runs."
      (let* ((sentinel-client (make-instance 'gui-app:client))
             (win (make-instance 'gui-window:lisp-window)))
        (with-fresh-gui-state (:client sentinel-client)
          (is (eq sentinel-client gui-app:*client*))
          (gui-window:note-damage win '(:x 2 :y 4 :w 6 :h 8))
          (is (equal '((:x 2 :y 4 :w 6 :h 8))
                     (gui-window:pending-damage win))))
        (is (not (eq sentinel-client gui-app:*client*)))))

(test gtk-menu-submenu-and-section-specs
      "PREPARE-SUBMENU returns a :SUBMENU list and PREPARE-SECTION returns a GIR object instance."
      (let ((sub (gui-menu:prepare-submenu "File"))
            (sec (gui-menu:prepare-section "Export" (gui-menu:build-items))))
        (is (consp sub))
        (is (eq :submenu (first sub)))
        (is (typep sec 'gir::object-instance))))

(test gtk-window-multiple-damage-rects-order
      "NOTE-DAMAGE appends multiple damage rectangles to PENDING-DAMAGE in order."
      (with-fresh-gui-state ()
        (let ((win (make-instance 'gui-window:lisp-window))
              (r1 '(:x 0 :y 0 :w 10 :h 10))
              (r2 '(:x 20 :y 30 :w 40 :h 50)))
          (gui-window:note-damage win r1)
          (gui-window:note-damage win r2)
          (is (equal (list r1 r2)
                     (gui-window:pending-damage win))))))

(test gtk-window-recreation-and-missing-close-safe
      "WINDOW-CREATION-FROM-SIMULATION replaces an existing window entry, and %HANDLE-WINDOW-CLOSE-REQUEST on an unknown key is safe."
      (with-fresh-gui-state ()
        (let ((win1 (make-instance 'gui-window:lisp-window))
              (win2 (make-instance 'gui-window:lisp-window)))
          (gui-window-gtk:window-creation-from-simulation :sim-win win1)
          (is (eq win1 (gui-app:window-get gui-app:*lisp-app* :sim-win)))
          (gui-window-gtk:window-creation-from-simulation :sim-win win2)
          (is (eq win2 (gui-app:window-get gui-app:*lisp-app* :sim-win)))
          (finishes (gui-window-gtk::%handle-window-close-request :does-not-exist))
          (is (eq win2 (gui-app:window-get gui-app:*lisp-app* :sim-win))))))

(test gtk-mouse-button-independent-state
      "MOUSE-BUTTON-PRESSED and MOUSE-BUTTON-RELEASED track distinct buttons independently."
      (with-fresh-gui-state ()
        (gui-app:mouse-button-pressed 1)
        (gui-app:mouse-button-pressed 3)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 3))
        (gui-app:mouse-button-released 1)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 3))
        (gui-app:mouse-button-released 3)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 3))))

(test gtk-menu-build-items-with-entries
      "BUILD-ITEMS returns a non-null items container and composes with PREPARE-SECTION."
      (let* ((items (gui-menu:build-items))
             (sec (gui-menu:prepare-section "Tools" items)))
        (is (not (null items)))
        (is (typep items 'gir::object-instance))
        (is (typep sec 'gir::object-instance))))

(test gtk-app-current-focus-window-switching
      "CURRENT-FOCUS-WINDOW tracks the active window and clears focus when that window closes."
      (with-fresh-gui-state ()
        (let ((win-a (make-instance 'gui-window:lisp-window))
              (win-b (make-instance 'gui-window:lisp-window)))
          (gui-window-gtk:window-creation-from-simulation :win-a win-a)
          (gui-window-gtk:window-creation-from-simulation :win-b win-b)
          (is-true (gui-app:current-focus-window gui-app:*lisp-app* win-b))
          (gui-window-gtk::%handle-window-close-request :win-b)
          (is (null (gui-app:window-get gui-app:*lisp-app* :win-b)))
          (is-false (gui-app:current-focus-window gui-app:*lisp-app* win-b))
          (is (eq win-a (gui-app:window-get gui-app:*lisp-app* :win-a))))))

(test gtk-client-callback-replacement
  "CLIENT-PROCESS-EVENT can be updated to route events to a new handler."
  (let* ((first-log '())
         (second-log '())
         (client (make-instance 'gui-app:client
                                :process-event (lambda (win ev args)
                                                 (push (list win ev args) first-log)))))
    (with-fresh-gui-state (:client client)
      (let ((win (make-instance 'gui-window:lisp-window :gir-window :cb-win)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :key-pressed '("x" "x" 45 nil))
        (setf (gui-app:client-process-event gui-app:*client*)
              (lambda (w e a)
                (push (list w e a) second-log)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :key-released '("x" "x" 45 nil))
        (is (= 1 (length first-log)))
        (is (equal `((,win :key-released ("x" "x" 45 nil)))
                   second-log))))))

(test gtk-mouse-button-repeated-press-release
      "Repeated MOUSE-BUTTON-PRESSED and MOUSE-BUTTON-RELEASED calls keep button state consistent."
      (with-fresh-gui-state ()
        (gui-app:mouse-button-pressed 2)
        (gui-app:mouse-button-pressed 2)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 2))
        (gui-app:mouse-button-released 2)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 2))
        (gui-app:mouse-button-released 2)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 2))))

(test gtk-window-initial-pending-damage-empty
      "A newly created LISP-WINDOW starts with NIL pending damage."
      (with-fresh-gui-state ()
        (let ((win (make-instance 'gui-window:lisp-window)))
          (is (null (gui-window:pending-damage win))))))

(test gtk-window-close-unfocused-keeps-focused
      "Closing an unfocused window removes it without disturbing the focused window."
      (with-fresh-gui-state ()
        (let ((win-a (make-instance 'gui-window:lisp-window))
              (win-b (make-instance 'gui-window:lisp-window)))
          (gui-window-gtk:window-creation-from-simulation :win-a win-a)
          (gui-window-gtk:window-creation-from-simulation :win-b win-b)
          (is-true (gui-app:current-focus-window gui-app:*lisp-app* win-b))
          (gui-window-gtk::%handle-window-close-request :win-a)
          (is (null (gui-app:window-get gui-app:*lisp-app* :win-a)))
          (is (eq win-b (gui-app:window-get gui-app:*lisp-app* :win-b)))
          (is-true (gui-app:current-focus-window gui-app:*lisp-app* win-b)))))

(test gtk-menu-prepare-submenu-distinct-titles
      "PREPARE-SUBMENU preserves distinct titles in :SUBMENU descriptors."
      (let ((file-sub (gui-menu:prepare-submenu "File"))
            (view-sub (gui-menu:prepare-submenu "View")))
        (is (consp file-sub))
        (is (eq :submenu (first file-sub)))
        (is (string= "File" (second file-sub)))
        (is (consp view-sub))
        (is (eq :submenu (first view-sub)))
        (is (string= "View" (second view-sub)))))

(test gtk-client-event-dispatch-order
  "CLIENT-PROCESS-EVENT preserves chronological order across multiple events."
  (let* ((events '())
         (client (make-instance 'gui-app:client
                                :process-event (lambda (win ev args)
                                                 (push (list ev args) events)))))
    (with-fresh-gui-state (:client client)
      (let ((win (make-instance 'gui-window:lisp-window :gir-window :order-win)))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :pointer-moved '(10 20))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :mouse-button-pressed '(1 10 20))
        (funcall (gui-app:client-process-event gui-app:*client*)
                 win :mouse-button-released '(1 10 20))
        (is (equal '((:pointer-moved (10 20))
                     (:mouse-button-pressed (1 10 20))
                     (:mouse-button-released (1 10 20)))
                   (nreverse events)))))))

(test gtk-fresh-gui-state-resets-mouse-buttons
      "WITH-FRESH-GUI-STATE resets held mouse button state between runs."
      (with-fresh-gui-state ()
        (gui-app:mouse-button-pressed 1)
        (gui-app:mouse-button-pressed 2)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 2)))
      (with-fresh-gui-state ()
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 2))))
