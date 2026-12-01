(in-package #:clops-gui-tests)

(def-suite clops-gui-suite
  :description "Headless unit tests for clops-gui.")

(in-suite clops-gui-suite)

(defun run-all-tests ()
  (run! 'clops-gui-suite))

;;; ========================= gui-color ========================================
(test gui-color-parsing-and-caching
  "Verify rgba-for-color parses valid colors, caches results, and errors on invalid names."
  (gui-color:clear-rgba-cache)
  (let ((first-rgba (gui-color:rgba-for-color "red")))
    (is (= 4 (length first-rgba)))
    (is (= 1.0 (first first-rgba)))
    (is (= 0.0 (second first-rgba)))
    (is (= 0.0 (third first-rgba)))
    ;; Second lookup should return the exact cached list object
    (is (eq first-rgba (gui-color:rgba-for-color "red"))))
  (gui-color:clear-rgba-cache)
  (signals error (gui-color:rgba-for-color "not-a-real-color-xyz")))

;;; ========================= gui-app & gui-window =============================
(test lisp-app-window-registration-and-mouse-state
  "Verify simulated window registration, lookup, removal, and mouse state tracking."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window)))
    (gui-window-gtk:window-creation-from-simulation :sim-win win)
    (is (eq win (gui-app:window-get gui-app:*lisp-app* :sim-win)))
    (is (gui-app:current-focus-window gui-app:*lisp-app* win))

    (gui-window:window-resize 640 480 win)
    (is (equal '(640 . 480) (gui-window:dimensions win)))

    (gui-app:mouse-motion-enter win 12 34)
    (is (equal '(12 . 34) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
    (is (gui-app:current-motion-window-p gui-app:*lisp-app* win))

    (gui-app:mouse-button-pressed 1)
    (is (= 1 (gui-app:mouse-button gui-app:*lisp-app*)))
    (gui-app:mouse-button-released 1)
    (is (= 0 (gui-app:mouse-button gui-app:*lisp-app*)))

    (gui-app:mouse-motion-leave)
    (is (null (gui-app:mouse-coordinates gui-app:*lisp-app*)))

    (gui-app:window-remove gui-app:*lisp-app* :sim-win)
    (is (null (gui-app:window-get gui-app:*lisp-app* :sim-win)))))

;;; ========================= gui-events =======================================
(test gui-events-dispatches-to-client-hook
  "Verify gui-events helpers forward structured events to *client-fn-process-event*."
  (let* ((received nil)
         (gui-events:*client-fn-process-event*
           (lambda (win event args)
             (setf received (list win event args)))))
    (gui-events:de-motion :w1 10 20)
    (is (equal '(:w1 :motion (10 20)) received))

    (gui-events:de-pressed :w1 1 30 40)
    (is (equal '(:w1 :pressed (1 30 40)) received))

    (gui-events:de-resize :w1 800 600)
    (is (equal '(:w1 :resize (800 600)) received))))

;;; ========================= gui-drawing ======================================
(test simulate-draw-func-binds-cairo-context
  "Verify simulate-draw-func creates an active Cairo context and invokes draw hook."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window))
         (drawn-win nil)
         (had-context nil)
         (gui-drawing:*client-fn-draw-objects*
           (lambda (w)
             (setf drawn-win w
                   had-context (not (null cairo:*context*)))
             (gui-color:set-rgba "blue"))))
    (gui-window-gtk:window-creation-from-simulation :draw-win win)
    (gui-window:window-resize 200 100 win)
    (gui-window:redraw-canvas win)
    (is (eq win drawn-win))
    (is-true had-context)))

;;; ========================= boxes ============================================
(test boxes-layout-and-hit-testing
  "Verify node-right/node-down layout sizing, absolute coordinates, and mouse-over-p."
  (let* ((boxes:*model* (boxes::make-model))
         (row (boxes:make-node-right 10 20 0 0 "gray"))
         (c1 (boxes:make-node-down 0 0 40 30 "red"))
         (c2 (boxes:make-node-down 0 0 60 50 "green")))
    (boxes::add-children row (list c1 c2))
    (is (= 100 (boxes:width row)))
    (is (= 50 (boxes:height row)))
    (boxes:absolute-coordinates row)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (is (= 10 (boxes:x (boxes::coordinates-absolute c1))))
    (is (= 50 (boxes:x (boxes::coordinates-absolute c2))))

    (setf (boxes::mouse-position boxes:*model*) '(60 . 30))
    (is-true (boxes:mouse-over-p c2))
    (is-false (boxes:mouse-over-p c1))
    (is-false (boxes:mouse-over-p row))))
