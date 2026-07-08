(in-package #:cl-scheme)

(defun load-script (filename env &key quiet)
  (with-open-file (script filename)
    (let ((eof (list nil))
          (result nil))
      (loop
        (let ((sexp (scheme-read script nil eof)))
          (if (eq sexp eof)
              (progn
                (when (null quiet)
                  (format t "~a~%" result))
                (return))
              (handler-case
                  (setq result (evaluate sexp env))
                (error (err) (format t "~a~%" err)))))))))

(defun load-scheme-files (env &key quiet)
  (loop for file in (uiop:directory-files (system-relative-pathname +scheme-path+))
        do (load-script file env :quiet quiet)))
