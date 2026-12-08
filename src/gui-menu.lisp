(declaim (optimize (speed 0) (safety 3) (debug 3)))

;; =================== package gui-menu ========================================
;; https://docs.gtk.org/gio/ctor.MenuItem.new_section.html ; ===================

(in-package #:gui-menu)

(defun %gir-object-name (obj)
  (let ((klass (when (find-symbol "GIR-CLASS-OF" :gir)
                 (funcall (find-symbol "GIR-CLASS-OF" :gir) obj))))
    (dolist (target (remove nil (list klass obj)))
      (dolist (sym-name '("INFO-NAME" "NAME-OF"))
        (let ((sym (find-symbol sym-name :gir)))
          (when (and sym
                     (fboundp sym)
                     (compute-applicable-methods (symbol-function sym) (list target)))
            (let ((val (funcall (symbol-function sym) target)))
              (when (stringp val)
                (return-from %gir-object-name val)))))))))

(defun %menu-item-p (item)
  (and (typep item 'gir::object-instance)
       (let ((klass (gir:gir-class-of item)))
         (or (eq klass (gir:nget gio:*ns* "MenuItem"))
             (equalp klass (gir:nget gio:*ns* "MenuItem"))))))

(defun prepare-radio-action (lisp-window app action-name default)
  (let ((action
          (gio:make-stateful-simple-action :name action-name
                                           :parameter-type (glib:make-variant-type
                                                            :type-string "s")
                                           :state (glib:make-string-variant
                                                   :string default))))
    (gio:action-map-add-action app action)
    (gtk4:connect action "activate"
                  (lambda (event parameter)
                    (declare (ignore event))
                    (gio:action-change-state action parameter)
                    (gui-events:de-menu-radio lisp-window
                                            action-name
                                            (glib:variant-string
                                             (gio:action-state action)))))
    (gobj:object-unref action)))

(defun prepare-item-radio (lisp-window app menu label action-name string)
  (declare (ignore lisp-window app))
  (format t "preparing radio item ~S~%" (list label action-name string))
  (let ((item (gio:make-menu-item :model menu
                                  :label label
                                  :detailed-action (format nil "app.~A" action-name))))
    (setf (gio:menu-item-action-and-target-value item)
          (list (format nil "app.~A" action-name)
                (glib:make-string-variant :string string)))
    item))

(defun prepare-item-bool (lisp-window app menu label action-name default &key (disabled nil))
  (let ((action (gio:make-stateful-simple-action :name action-name
                                                 :parameter-type nil
                                                 :state (glib:make-boolean-variant
                                                         :value default))))
    (when disabled
      (setf (gio:simple-action-enabled-p action) nil))
    (gio:action-map-add-action app action)

    (gtk4:connect action "activate"
                  (lambda (event parameter)
                    (declare (ignore event parameter))
                    (let ((next-val (if (zerop (glib:variant-hash (gio:action-state action)))
                                        t
                                        nil)))
                      (gio:action-change-state action
                                               (glib:make-boolean-variant :value next-val))
                      (gui-events:de-menu-bool lisp-window
                                             action-name
                                             (glib:variant-hash (gio:action-state action))))))
    (gobj:object-unref action))

  (gio:make-menu-item :model menu
                      :label label
                      :detailed-action (format nil "app.~A" action-name)))

(defun prepare-item-simple (lisp-window app menu label action-name &key (disabled nil))
  (let ((action (gio:make-simple-action :name action-name
                                        :parameter-type nil)))
    (when disabled
      (setf (gio:simple-action-enabled-p action) nil))
    (gio:action-map-add-action app action)

    (gtk4:connect action "activate"
                  (lambda (event parameter)
                    (declare (ignore event parameter))
                    (gui-events:de-menu-simple lisp-window action-name)))
    (gobj:object-unref action))

  (gio:make-menu-item :model menu
                      :label label
                      :detailed-action (format nil "app.~A" action-name)))

(defun prepare-section (label section)
  (gio:make-section-menu-item
   :label label
   :section section))

(defun prepare-submenu (label &rest submenu-items)
  (list :submenu label
        (apply #'build-items submenu-items)))

(defun build-items (&rest items)
  (let ((submenu (gio:make-menu)))
    (apply #'build-menu submenu items)
    submenu))

(defun build-menu (submenu &rest items)
  (loop for i in items
        do (cond
             ((%menu-item-p i)
              (gio:menu-append-item submenu i))
             ((and (consp i)
                   (eq :submenu (first i)))
              (gio:menu-append-submenu submenu (second i) (third i)))
             (t
              (error "unexpected menu item or option ~S" i)))))

;; ================================= MENU code ends here =======================
