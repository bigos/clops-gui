(defpackage #:gui-color
  (:use #:cl)
  (:export
   #:clear-rgba-cache
   #:rgba-for-color
   #:set-rgba))

(in-package #:gui-color)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

(cffi:defcstruct gdk-rgba
  (red   :float)
  (green :float)
  (blue  :float)
  (alpha :float))

(defparameter *rgba-cache* (make-hash-table :test #'equal))

(defun clear-rgba-cache ()
  (clrhash *rgba-cache*))

(defun %gdk-ns ()
  (let* ((pkg (or (find-package :gdk)
                  (error "GDK package is not loaded yet")))
         (ns-sym (or (find-symbol "*NS*" pkg)
                     (error "GDK:*NS* is not defined yet"))))
    (unless (boundp ns-sym)
      (error "GDK:*NS* is unbound"))
    (symbol-value ns-sym)))

(defun %gdk-rgba-parse (pointer color)
  (let* ((pkg (or (find-package :gdk)
                  (error "GDK package is not loaded yet")))
         (fn-sym (or (find-symbol "RGBA-PARSE" pkg)
                     (error "GDK:RGBA-PARSE is not defined yet"))))
    (funcall (symbol-function fn-sym) pointer color)))

(defun %gdk-ns ()
  (let ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir))))
    (funcall req "Gdk" "4.0")))

(defun color-to-rgba (color)
  (let ((gdk-ns (%gdk-ns)))
    (cffi:with-foreign-object (rgba '(:struct gdk-rgba))
      (let ((pointer (make-instance 'gir::struct-instance
                                    :class (gir:nget gdk-ns "RGBA")
                                    :this rgba)))
        (let ((valid-color (gir:invoke pointer "parse" color)))
          (cffi:with-foreign-slots ((red green blue alpha) rgba (:struct gdk-rgba))
            (list valid-color red green blue alpha)))))))

(defun rgba-for-color (color)
  (multiple-value-bind (cached presentp)
      (gethash color *rgba-cache*)
    (if presentp
        cached
        (let ((parsed (color-to-rgba color)))
          (unless (first parsed)
            (error "~S is not a valid color" color))
          (let ((rgba-values (rest parsed)))
            (setf (gethash color *rgba-cache*) rgba-values)
            rgba-values)))))

(defun set-rgba (color)
  (apply #'cairo:set-source-rgba (rgba-for-color color)))
