(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defpackage #:bigos-macros
  (:use #:cl)
  (:export
   #:aif
   #:aif2
   #:awhen
   #:it
   #:define-lambda-hook
   #:add-lambda-hook
   #:remove-lambda-hook
   #:run-lambda-hooks
   #:define-generic-hook
   #:add-generic-hook
   #:remove-generic-hook
   #:run-generic-hooks
   #:define-hook
   #:add-hook
   #:remove-hook
   #:run-hooks))

(in-package #:bigos-macros)

(defmacro aif (test-form then-form &optional else-form)
  `(let ((it ,test-form))
     (if it
         ,then-form
         ,else-form)))

(defmacro aif2 (test &optional then else)
  (let ((win (gensym)))
    `(multiple-value-bind (it ,win) ,test
       (if (or it ,win)
           ,then
           ,else))))

(defmacro awhen (test-form &body body)
  `(aif ,test-form
        (progn ,@body)))

(defmacro define-lambda-hook (name)
  (let ((hooks-var (intern (format nil "*~A-HOOKS*" (symbol-name name)) *package*))
        (add-fn (intern (format nil "ADD-~A-HOOK" (symbol-name name)) *package*))
        (remove-fn (intern (format nil "REMOVE-~A-HOOK" (symbol-name name)) *package*))
        (run-fn (intern (format nil "RUN-~A-HOOKS" (symbol-name name)) *package*)))
    `(progn
       (defparameter ,hooks-var '())
       (defun ,add-fn (fn)
         (pushnew fn ,hooks-var))
       (defun ,remove-fn (fn)
         (setf ,hooks-var (remove fn ,hooks-var)))
       (defun ,run-fn (&rest args)
         (dolist (fn ,hooks-var)
           (apply fn args))))))

(defmacro add-lambda-hook (name fn)
  (let ((add-fn (intern (format nil "ADD-~A-HOOK" (symbol-name name)) *package*)))
    `(,add-fn ,fn)))

(defmacro remove-lambda-hook (name fn)
  (let ((remove-fn (intern (format nil "REMOVE-~A-HOOK" (symbol-name name)) *package*)))
    `(,remove-fn ,fn)))

(defmacro run-lambda-hooks (name &rest args)
  (let ((run-fn (intern (format nil "RUN-~A-HOOKS" (symbol-name name)) *package*)))
    `(,run-fn ,@args)))

(defmacro define-generic-hook (name)
  (let ((hooks-var (intern (format nil "*~A-HOOKS*" (symbol-name name)) *package*))
        (add-fn (intern (format nil "ADD-~A-HOOK" (symbol-name name)) *package*))
        (remove-fn (intern (format nil "REMOVE-~A-HOOK" (symbol-name name)) *package*))
        (run-fn (intern (format nil "RUN-~A-HOOKS" (symbol-name name)) *package*)))
    `(progn
       (defparameter ,hooks-var '())
       (defgeneric ,add-fn (obj))
       (defgeneric ,remove-fn (obj))
       (defgeneric ,run-fn (&rest args))
       (defmethod ,add-fn ((obj t))
         (pushnew obj ,hooks-var))
       (defmethod ,remove-fn ((obj t))
         (setf ,hooks-var (remove obj ,hooks-var)))
       (defmethod ,run-fn (&rest args)
         (declare (ignore args))
         (dolist (obj ,hooks-var)
           (warn "generic hook object ~S" obj))))))

(defmacro add-generic-hook (name obj)
  (let ((add-fn (intern (format nil "ADD-~A-HOOK" (symbol-name name)) *package*)))
    `(,add-fn ,obj)))

(defmacro remove-generic-hook (name obj)
  (let ((remove-fn (intern (format nil "REMOVE-~A-HOOK" (symbol-name name)) *package*)))
    `(,remove-fn ,obj)))

(defmacro run-generic-hooks (name &rest args)
  (let ((run-fn (intern (format nil "RUN-~A-HOOKS" (symbol-name name)) *package*)))
    `(,run-fn ,@args)))

(defmacro define-hook (name)
  `(progn
     (define-lambda-hook ,name)
     (define-generic-hook ,name)))

(defmacro add-hook (name fn-or-obj)
  `(if (functionp ,fn-or-obj)
       (add-lambda-hook ,name ,fn-or-obj)
       (add-generic-hook ,name ,fn-or-obj)))

(defmacro remove-hook (name fn-or-obj)
  `(if (functionp ,fn-or-obj)
       (remove-lambda-hook ,name ,fn-or-obj)
       (remove-generic-hook ,name ,fn-or-obj)))

(defmacro run-hooks (name &rest args)
  `(progn
     (run-lambda-hooks ,name ,@args)
     (run-generic-hooks ,name ,@args)))
