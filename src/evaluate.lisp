(in-package #:cl-scheme)

(defparameter *special-forms* nil
  "Set of all possible Scheme special forms.")

(defun procedurep (item)
  (and (consp item) (eq 'procedure (tag item))))

(defun macrop (item)
  (and (consp item) (eq 'macro (tag item))))

(defun special-form-p (expr)
  (and (consp expr)
       (symbolp (car expr))
       (member (car expr) *special-forms* :test #'string-equal)))

(defun evaluate-special-form (expr env)
  (if (member (car expr) *special-forms* :test #'string-equal)
      (funcall (intern
                (concatenate 'string "EVALUATE-" (string-upcase (string (car expr))))
                :cl-scheme)
               (cdr expr) env)
      (error "Form ~a not implemented (this should never happend).~%" (car expr))))

(defun evaluate-arguments (args env)
  (mapcar #'(lambda (form)
              (evaluate form env))
          args))

(defun evaluate-application (expr env)
  (with-expression (raw-operator raw-arguments) expr
    (let ((operator (evaluate raw-operator env)))
      (cond ((functionp operator)
             (apply operator (evaluate-arguments raw-arguments env)))
            ((or (procedurep operator) (macrop operator))
             (funcall (operator-lambda operator) raw-arguments env))
            (t (error "~a not callable" raw-operator))))))

(defun self-evaluating-p (expr)
  (or (numberp expr) (stringp expr) (keywordp expr) (vectorp expr)))

(defun variablep (expr) (symbolp expr))

(defun applicationp (expr) (consp expr))

(defun lookup-variable (expr env) (env-lookup env expr))

(defun evaluate (expr env)
  (cond
    ((self-evaluating-p expr) expr)
    ((special-form-p expr) (evaluate-special-form expr env))
    ((variablep expr) (lookup-variable expr env))
    ((applicationp expr) (evaluate-application expr env))
    ((atom expr) expr)
    (t (error "Unknown expression ~a" expr))))

(defun evaluate-body (body env)
  (let ((result (evaluate (car body) env)))
    (if (null (cdr body))
        result
        (evaluate-body (cdr body) env))))
