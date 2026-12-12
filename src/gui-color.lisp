(in-package #:cl-user)

(defpackage #:gui-color
  (:use #:cl)
  (:export
   #:*rgba-cache*
   #:gdk-rgba
   #:color-to-rgba
   #:clear-rgba-cache
   #:rgba-for-color
   #:set-rgba))

(in-package #:gui-color)

(defparameter *rgba-cache* (make-hash-table :test #'equal))

(cffi:defcstruct gdk-rgba
  (red :float)
  (green :float)
  (blue :float)
  (alpha :float))

(defun %gdk-ns ()
  (let ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir))))
    (funcall req "Gdk" "4.0")))

(defun color-to-rgba (color)
  (let ((gdk-ns (%gdk-ns)))
    (cffi:with-foreign-object (rgba '(:struct gdk-rgba))
      (let ((pointer (make-instance 'gir::struct-instance
                                    :class (gir:nget gdk-ns "RGBA")
                                    :this rgba)))
        (let ((valid-color (funcall (gir:nget pointer "parse") color)))
          (cffi:with-foreign-slots ((red green blue alpha) rgba (:struct gdk-rgba))
            (list valid-color red green blue alpha)))))))

(defun clear-rgba-cache ()
  (clrhash *rgba-cache*))

(defun rgba-for-color (color)
  (or (gethash color *rgba-cache*)
      (destructuring-bind (valid-p red green blue alpha)
          (color-to-rgba color)
        (unless valid-p
          (error "Invalid color specification: ~S" color))
        (let ((rgba (list red green blue alpha)))
          (setf (gethash color *rgba-cache*) rgba)
          rgba))))

(defun set-rgba (color)
  (destructuring-bind (red green blue alpha)
      (rgba-for-color color)
    (cairo:set-source-rgba red green blue alpha)))
