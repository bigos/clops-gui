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

(defun %pkg-sym (pkg-name sym-name)
  (let* ((pkg (or (find-package pkg-name)
                  (error "~A package is not loaded yet" pkg-name)))
         (sym (or (find-symbol (string sym-name) pkg)
                  (error "~A:~A is not defined yet" pkg-name sym-name))))
    sym))

(defun %pkg-call (pkg-name fn-name &rest args)
  (apply (symbol-function (%pkg-sym pkg-name fn-name)) args))

(defun %pkg-setf (pkg-name fn-name value &rest args)
  (apply (fdefinition `(setf ,(%pkg-sym pkg-name fn-name))) value args))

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

(defun prepare-radio-action (lisp-window app action-name default)
  (let ((action
          (%pkg-call :gio "MAKE-STATEFUL-SIMPLE-ACTION"
                     :name action-name
                     :parameter-type (%pkg-call :glib "MAKE-VARIANT-TYPE"
                                                :type-string "s")
                     :state (%pkg-call :glib "MAKE-STRING-VARIANT"
                                        :string default))))
    (%pkg-call :gio "ACTION-MAP-ADD-ACTION" app action)
    (%pkg-call :gtk4 "CONNECT" action "activate"
               (lambda (event parameter)
                 (declare (ignore event))
                 (%pkg-call :gio "ACTION-CHANGE-STATE" action parameter)
                 (gui-events:de-menu-radio lisp-window
                                         action-name
                                         (%pkg-call :glib "VARIANT-STRING"
                                                    (%pkg-call :gio "ACTION-STATE" action)))))
    (%pkg-call :gobj "OBJECT-UNREF" action)))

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
  (let ((action (%pkg-call :gio "MAKE-STATEFUL-SIMPLE-ACTION"
                           :name action-name
                           :parameter-type nil
                           :state (%pkg-call :glib "MAKE-BOOLEAN-VARIANT"
                                              :value default))))
    (when disabled
      (%pkg-setf :gio "SIMPLE-ACTION-ENABLED-P" nil action))
    (%pkg-call :gio "ACTION-MAP-ADD-ACTION" app action)

    (%pkg-call :gtk4 "CONNECT" action "activate"
               (lambda (event parameter)
                 (declare (ignore event parameter))
                 (let ((next-val (if (zerop (%pkg-call :glib "VARIANT-HASH"
                                                       (%pkg-call :gio "ACTION-STATE" action)))
                                     t
                                     nil)))
                   (%pkg-call :gio "ACTION-CHANGE-STATE"
                              action
                              (%pkg-call :glib "MAKE-BOOLEAN-VARIANT" :value next-val))
                   (gui-events:de-menu-bool lisp-window
                                          action-name
                                          (%pkg-call :glib "VARIANT-HASH"
                                                     (%pkg-call :gio "ACTION-STATE" action))))))
    (%pkg-call :gobj "OBJECT-UNREF" action))

  (%make-menu-item :model menu
                  :label label
                  :detailed-action (format nil "app.~A" action-name)))

(defun prepare-item-simple (lisp-window app menu label action-name &key (disabled nil))
  (let ((action (%pkg-call :gio "MAKE-SIMPLE-ACTION"
                           :name action-name
                           :parameter-type nil)))
    (when disabled
      (%pkg-setf :gio "SIMPLE-ACTION-ENABLED-P" nil action))
    (%pkg-call :gio "ACTION-MAP-ADD-ACTION" app action)

    (%pkg-call :gtk4 "CONNECT" action "activate"
               (lambda (event parameter)
                 (declare (ignore event parameter))
                 (gui-events:de-menu-simple lisp-window action-name)))
    (%pkg-call :gobj "OBJECT-UNREF" action))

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
