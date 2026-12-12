(declaim (optimize (speed 0) (safety 3) (debug 3)))

;; =================== package gui-menu ========================================
;; https://docs.gtk.org/gio/ctor.MenuItem.new_section.html ; ===================

(defpackage #:gui-menu
  (:use #:cl)
  (:export
   #:build-items
   #:build-menu
   #:prepare-item-bool
   #:prepare-item-radio
   #:prepare-item-simple
   #:prepare-radio-action
   #:prepare-section
   #:prepare-submenu))

(in-package #:gui-menu)

(defun %gir-require (ns-name version)
  (let ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir))))
    (funcall req ns-name version)))

(defun %gio-ns ()
  (%gir-require "Gio" "2.0"))

(defun %glib-ns ()
  (%gir-require "GLib" "2.0"))

(defun %gio-ctor (type-name &optional (ctor-name "new"))
  (gir:nget (%gio-ns) type-name ctor-name))

(defun %glib-ctor (type-name ctor-name)
  (gir:nget (%glib-ns) type-name ctor-name))

(defun %menu-item-p (item)
  "True when ITEM is a GIO MenuItem."
  (and (typep item 'gir::object-instance)
       (eq (gir:gir-class-of item)
           (gir:nget (%gio-ns) "MenuItem"))))

(defun %make-menu ()
  (funcall (%gio-ctor "Menu" "new")))

(defun %make-menu-item (&key model label detailed-action)
  (let ((item (funcall (%gio-ctor "MenuItem" "new")
                       (or label "")
                       (or detailed-action ""))))
    (when model
      (funcall (gir:nget model "append_item") item))
    item))

(defun %make-section-menu-item (&key label section)
  (let ((ctor (gir:nget (%gio-ns) "MenuItem" "new_section")))
    (funcall ctor (or label "") section)))

(defun %add-action-and-unref (app action)
  (when app
    (funcall (gir:nget app "add_action") action))
  (funcall (gir:nget action "unref")))

(defun prepare-radio-action (lisp-window app action-name default)
  (let* ((param-type (funcall (%glib-ctor "VariantType" "new") "s"))
         (init-state (funcall (%glib-ctor "Variant" "new_string") default))
         (action (funcall (%gio-ctor "SimpleAction" "new_stateful")
                          action-name
                          param-type
                          init-state)))
    (gir:connect action "activate"
                 (lambda (source parameter)
                   (declare (ignore source))
                   (let* ((next-str (if parameter
                                        (funcall (gir:nget parameter "get_string"))
                                        default))
                          (next-var (funcall (%glib-ctor "Variant" "new_string") next-str)))
                     (funcall (gir:nget action "set_state") next-var)
                     (gui-events:de-menu-radio lisp-window action-name next-str))))
    (%add-action-and-unref app action)))

(defun prepare-item-radio (lisp-window app menu label action-name string)
  (declare (ignore lisp-window app))
  (let* ((detailed-action (format nil "app.~A" action-name))
         (item (%make-menu-item :model menu
                                :label label
                                :detailed-action detailed-action))
         (variant-ctor (gir:nget (%glib-ns) "Variant" "new_string"))
         (target-variant (funcall variant-ctor string)))
    (funcall (gir:nget item "set_action_and_target_value") detailed-action target-variant)
    item))

(defun prepare-item-bool (lisp-window app menu label action-name default &key (disabled nil))
  (let* ((init-state (funcall (%glib-ctor "Variant" "new_boolean") (if default t nil)))
         (current-bool (if default t nil))
         (action (funcall (%gio-ctor "SimpleAction" "new_stateful")
                          action-name
                          nil
                          init-state)))
    (when disabled
      (funcall (gir:nget action "set_enabled") nil))
    (gir:connect action "activate"
                 (lambda (source parameter)
                   (declare (ignore source parameter))
                   (let* ((next-bool (not current-bool))
                          (next-var (funcall (%glib-ctor "Variant" "new_boolean") next-bool)))
                     (setf current-bool next-bool)
                     (funcall (gir:nget action "set_state") next-var)
                     (gui-events:de-menu-bool lisp-window action-name next-bool))))
    (%add-action-and-unref app action))

  (%make-menu-item :model menu
                  :label label
                  :detailed-action (format nil "app.~A" action-name)))

(defun prepare-item-simple (lisp-window app menu label action-name &key (disabled nil))
  (let ((action (funcall (%gio-ctor "SimpleAction" "new")
                         action-name
                         nil)))
    (when disabled
      (funcall (gir:nget action "set_enabled") nil))
    (gir:connect action "activate"
                 (lambda (source parameter)
                   (declare (ignore source parameter))
                   (gui-events:de-menu-simple lisp-window action-name)))
    (%add-action-and-unref app action))

  (%make-menu-item :model menu
                  :label label
                  :detailed-action (format nil "app.~A" action-name)))

(defun prepare-section (label section)
  (%make-section-menu-item :label label :section section))

(defun prepare-submenu (label &rest submenu-items)
  (list :submenu label
        (apply #'build-items submenu-items)))

(defun build-items (&rest items)
  (let ((submenu (%make-menu)))
    (apply #'build-menu submenu items)
    submenu))

(defun build-menu (submenu &rest items)
  (loop for i in items
        do (cond
             ((%menu-item-p i)
              (funcall (gir:nget submenu "append_item") i))
             ((and (consp i)
                   (eq :submenu (first i)))
              (funcall (gir:nget submenu "append_submenu") (second i) (third i)))
             (t
              (error "unexpected menu item or option ~S" i)))))

;; ================================= MENU code ends here =======================
