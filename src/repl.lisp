(in-package #:cl-scheme)

(defun prompt-expr ()
  (format *query-io* "λ> ")
  (force-output *query-io*)
  (scheme-read *standard-input*))

(defun repl ()
  (let ((env (create-global-env :alist-env)))
    (loop
      (handler-case
          (let ((result (evaluate (prompt-expr) env)))
            (cond ((equal result :quit) (return))
                  ((eq result t) (format t "#t~%"))
                  ((eq result :env) (format t "~a~%" (env-frames env)))
                  ((eq result :frame) (format t "~a~%" (first-frame env)))
                  (t (format t "~a~%" result))))
        (end-of-file () (return))
        (error (err) (format t "~a~%" err))))
    (format t "Bye!")))
