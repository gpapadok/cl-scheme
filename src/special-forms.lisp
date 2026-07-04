(in-package #:cl-scheme)

(define-condition malformed-special (error)
  ((form-name :initarg :form-name
              :initform ""
              :accessor form-name)
   (n-args :initarg :n-args
           :initform 0
           :accessor n-args))
  (:report
   (lambda (condition stream)
     (with-slots (form-name n-args) condition
       (format stream "Invalid number of args to `~a`: ~d~%" form-name n-args)))))

(define-condition syntax-error (error)
    ((form-name :initarg :form-name
                :initform ""
                :accessor form-name)
     (message :initarg :message
              :initform "unknown message"
              :accessor error-message))
  (:report
   (lambda (condition stream)
     (with-slots (form-name message) condition
       (format stream "~a in `~a`~%" message form-name)))))

(defun create-procedure (params body proc-env)
  (cons
   'procedure
   (lambda (args env)
     (evaluate-body body
                    (env-extend
                     params
                     (mapcar #'(lambda (form)
                                 (funcall #'evaluate form env))
                             args)
                     proc-env)))))

(defun create-macro (params body macro-env)
  (cons
   'macro
   (lambda (args env)
     (evaluate
      (evaluate-body body (env-extend params
                                      args
                                      macro-env))
      env))))

(defmacro defspecial (name lambda-list &body body)
  "Defines a special form evaluation function and pushes it in
the global special form alist"
  (let ((fn-name (read-from-string
                  (concatenate 'string "EVALUATE-" (string name)))))
    `(progn
       (defun ,fn-name
         ,lambda-list
         ,@body)

       (pushnew ',name *special-forms*))))

(defconstant +quasiquote-symbol+
  (or #+SBCL 'sb-int:quasiquote
      nil)
  "Implementation specific quasiquote symbol")
(eval-when (:compile-toplevel :load-toplevel)
  (pushnew +quasiquote-symbol+ *special-forms*))

(defspecial if (args env)
  (if (<= 2 (length args) 3)
      (if (evaluate (if-condition args) env)
          (evaluate (if-then args) env)
          (evaluate (if-else args) env))
      (error 'malformed-special :form-name 'if :n-args (length args))))

(defspecial or (args env)
  (or (evaluate (car args) env)
      (when (consp (cdr args))
        (funcall #'evaluate
                 `(or ,@(cdr args)) env))))

(defspecial and (args env)
  (let ((first (evaluate (car args) env)))
    (if (and first (consp (cdr args)))
        (evaluate `(and ,@(cdr args)) env)
        first)))

(defspecial define (args env)
  (if (valid-define-args-p args)
      (env-define! env
                   (definition-variable args)
                   (evaluate (definition-value args) env))
      (error 'malformed-special :form-name 'define :n-args (length args))))

(defspecial cond (args env)
  (labels ((recur (clauses)
             (if (null clauses)
                 nil
                 (let ((clause (car clauses)))
                   (if (evaluate (clause-predicate clause) env)
                       (evaluate (clause-body clause) env)
                       (recur (cdr clauses)))))))
    (recur args)))

(defun check-duplicate-bindings (bindings)
  (let ((vars (mapcar #'car bindings)))
    (when (/= (length vars)
              (length (remove-duplicates vars :test #'string-equal)))
      (error 'syntax-error :vars vars))))

(defspecial let (args env)
  (if (consp (car args))
      (progn
        (check-duplicate-bindings (car args))
        (let ((values (mapcar #'second (car args)))
              (proc (create-procedure (mapcar #'car (car args))
                                      (cdr args)
                                      env)))
          (funcall (cdr proc) values env)))
      ;; Named let
      (progn
        (check-duplicate-bindings (second args))
        (let* ((name (car args))
               (values (mapcar #'second (second args)))
               (proc-env (env-copy env)) ; This may be inefficient
               (proc (create-procedure (mapcar #'car (second args))
                                       (cddr args)
                                       proc-env)))
          (env-define! proc-env name proc)
          (funcall (cdr proc) values proc-env)))))

(defspecial let* (args env)
  (evaluate-body (cdr args)
                 (env-extend-with-bindings* env (car args))))

(defspecial letrec (args env)
  (let ((letenv (env-copy env)))
    (dolist (s (mapcar #'car (car args)))
      (env-define! letenv s nil))
    (dolist (binding (car args))
      (env-set! letenv
                  (car binding)
                  (evaluate (second binding) letenv)))
    (evaluate-body (cdr args) letenv)))

(defspecial begin (args env)
  (evaluate-body args env))

(defspecial lambda (args env)
  (create-procedure (lambda-parameters args)
                    (lambda-body args)
                    env))

(defspecial quote (args env)
  (declare (ignore env))
  (if (= (length args) 1)
      (form-of-quote args)
      (error 'malformed-special :form-name 'quote :n-args (length args))))

(defspecial quasiquote (args env)
  (labels ((unquote-quasiquoted (form env)
             (if (atom form)
                 form
                 (cond ((and (symbolp (car form))
                             (string-equal 'unquote (car form)))
                        (evaluate (second form) env))
                       ((contains-comma@-p form)
                        (flet ((sym-position (sym sexp)
                                 (position sym
                                           sexp
                                           :test #'(lambda (item x)
                                                     (and (consp x)
                                                          (symbolp (car x))
                                                          (string-equal item (car x)))))))
                          (let ((pos (sym-position 'unquote-splicing form)))
                            (append (unquote-quasiquoted (subseq form 0 pos) env)
                                    (evaluate (cadr (nth pos form)) env)
                                    (unquote-quasiquoted (subseq form (1+ pos)) env)))))
                       (:else
                        (cons (unquote-quasiquoted (car form) env)
                              (unquote-quasiquoted (cdr form) env)))))))
    (if (= (length args) 1)
        (unquote-quasiquoted (car args) env)
        (error 'malformed-special :form-name 'unquote-quasiquoted :n-args (length args)))))

(defspecial define-macro (args env)
  (env-define! env (caar args) (create-macro (cdar args) (cdr args) env))
  (caar args))

(defspecial set! (args env)
  (if (= (length args) 2)
      (if (env-lookup env (assignment-variable args))
          (env-set! env (assignment-variable args) (evaluate (assignment-value args) env))
          (error "~a undefined~%" (car args)))
      (error 'malformed-special :form-name 'set! :n-args (length args))))
(defspecial set-car! (args env)
  (if (= (length args) 2)
      (let ((place (evaluate (assignment-variable args) env))
            (val   (evaluate (assignment-value args) env)))
        (if (consp place)
            (setf (car place) val)
            (error "~a is not a pair" (assignment-variable args))))
      (error 'malformed-special :form-name 'set-car! :n-args (length args))))

(defspecial set-cdr! (args env)
  (if (= (length args) 2)
      (let ((place (evaluate (assignment-variable args) env))
            (val   (evaluate (assignment-value args) env)))
        (if (consp place)
            (setf (cdr place) val)
            (error "~a is not a pair" (assignment-variable args))))
      (error 'malformed-special :form-name 'set-cdr! :n-args (length args))))

(defspecial case (args env)
  (let ((test (evaluate (car args) env)))
    (loop
      named case-form
      for clause in (cdr args)
      do (when (or (and (symbolp (car clause))
                        (string-equal 'else (car clause)))
                   (member test (car clause)))
           (return-from case-form
             (evaluate (cadr clause) env))))))

(defspecial do (args env)
  (destructuring-bind (varlist endlist . body) args
    (let ((params (mapcar #'car varlist))
          (args (mapcar #'second varlist)))
      (do ((doenv (env-extend params
                              (mapcar #'(lambda (arg)
                                          (evaluate arg env))
                                      args)
                              env)
                  (env-extend-with-bindings
                   doenv
                   (mapcar #'(lambda (lst)
                               (list (car lst) (evaluate (third lst) doenv)))
                           (remove-if-not #'third varlist)))))
          ((evaluate (car endlist) doenv)
           (evaluate-body (cdr endlist) doenv))
        (evaluate-body body doenv)))))

(defspecial delay (args env)
  (if (= (length args) 1)
      (let ((evaluated nil)
            (result nil))
        (lambda ()
          (if evaluated
              result
              (setf evaluated t
                    result (evaluate (car args) env)))))
      (error 'malformed-special :form-name 'delay :n-args (length args))))

(defspecial force (args env)
  (if (= (length args) 1)
      (funcall (evaluate (car args) env))
      (error 'malformed-special :form-name 'force :n-args (length args))))
