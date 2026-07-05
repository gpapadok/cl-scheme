(in-package #:cl-scheme)

(defmacro if-let (binding-form true-expression &optional false-expression)
  `(let (,binding-form)
     (if ,(car binding-form)
         ,true-expression
         ,false-expression)))

(defun push-cdr! (obj place)
  (setf (cdr place) (cons obj (cdr place))))

(defun tag (item) (car item))

(defun if-condition (form) (car form))
(defun if-then (form) (second form))
(defun if-else (form) (third form))

(defun clause-predicate (form) (car form))
(defun clause-body (form) (second form))

(defun lambda-parameters (form) (car form))
(defun lambda-body (form) (cdr form))

(defun form-of-quote (form) (car form))

(defun contains-comma@-p (sexp)
  (some #'(lambda (x)
            (and (consp x)
                 (symbolp (car x))
                 (string-equal 'unquote-splicing (car x))))
        sexp))

(defun assignment-variable (form) (car form))
(defun assignment-value (form) (second form))

(defun expression-operator (expr) (car expr))
(defun expression-arguments (expr) (cdr expr))
(defun operator-lambda (expr) (cdr expr))

(defun compose (&rest fns)
  "Return a new function that is the composition of the given functions."
  (if (null fns)
      #'identity
      (let ((fns (reverse fns)))
        (lambda (x)
          (reduce (lambda (v f) (funcall f v))
                  fns
                  :initial-value x)))))

(defmacro with-expression ((operator-sym arguments-sym) expression &body body)
  `(let ((,operator-sym (expression-operator ,expression))
         (,arguments-sym (expression-arguments ,expression)))
     ,@body))

(defun valid-define-args-p (form)
  (or (consp (car form))
      (= (length form) 2)))

(defun definition-variable (form)
  (if (consp (car form))
      (caar form)
      (car form)))

(defun definition-value (form)
  (if (consp (car form))
      `(lambda ,(cdar form) ,@(cdr form))
      (second form)))

(defun system-relative-pathname (path)
  (asdf:system-relative-pathname :cl-scheme path))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +scheme-path+ "src/scm/"))

(defun scheme-pathname (path)
  (system-relative-pathname (merge-pathnames path +scheme-path+)))
