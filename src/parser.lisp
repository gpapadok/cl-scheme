(in-package #:cl-scheme)

;;; ============================================================
;;; Scheme Reader / Parser
;;;
;;; A hand-written recursive-descent parser that turns a character
;;; stream into CL values matching the evaluator's expected AST.
;;;
;;; Design notes
;;; ------------
;;; * Does NOT touch CL's *readtable* — all parsing is manual.
;;; * Scheme symbols are interned in #:cl-scheme preserving lowercase.
;;; * Boolean literals map to cl:t / cl:nil.
;;; * Quasiquote / unquote / unquote-splicing expand to plain
;;;   cl-scheme symbols, removing the SBCL sb-int:quasiquote dependency.
;;; * Datum comments (#;), line comments (;) and block comments
;;;   (#| ... |#) are all supported.
;;; ============================================================

;;; ------------------------------------------------------------------
;;; Conditions
;;; ------------------------------------------------------------------

(define-condition scheme-read-error (error)
  ((message  :initarg :message  :reader scheme-read-error-message)
   (line     :initarg :line     :initform nil :reader scheme-read-error-line)
   (column   :initarg :column   :initform nil :reader scheme-read-error-column))
  (:report
   (lambda (c s)
     (with-slots (message line column) c
       (if (and line column)
           (format s "Scheme read error at ~d:~d: ~a" line column message)
           (format s "Scheme read error: ~a" message))))))

(defun read-error (fmt &rest args)
  (error 'scheme-read-error :message (apply #'format nil fmt args)))

;;; ------------------------------------------------------------------
;;; Public API
;;; ------------------------------------------------------------------

(defun scheme-read (stream &optional (eof-error-p t) eof-value)
  "Read one Scheme datum from STREAM.
If EOF-ERROR-P is nil and end-of-file is reached before any token,
returns EOF-VALUE instead of signalling an error."
  (declare (ignore stream eof-error-p eof-value))
  (error "Not implemented yet."))

(defun scheme-read-from-string (string &optional (eof-error-p t) eof-value)
  "Read one Scheme datum from STRING."
  (declare (ignore string eof-error-p eof-value))
  (error "Not implemented yet."))

(defun scheme-read-all (stream)
  "Read all Scheme datums from STREAM, returning them as a list."
  (declare (ignore stream))
  (error "Not implemented yet."))

(defun scheme-read-all-from-string (string)
  "Read all Scheme datums from STRING, returning them as a list."
  (declare (ignore string))
  (error "Not implemented yet."))

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(defun whitespace-char-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page) :test #'char=))

(defun delimiter-char-p (ch)
  "Characters that end a token in Scheme."
  (or (whitespace-char-p ch)
      (member ch '(#\( #\) #\[ #\] #\" #\; #\,) :test #'char=)))

(defun skip-whitespace (stream)
  "Consume whitespace characters from STREAM."
  (loop
    for ch = (peek-char nil stream nil nil)
    while (and ch (whitespace-char-p ch))
    do (read-char stream)))

(defun skip-line-comment (stream)
  "Skip from current position to end of line."
  (loop
    for ch = (read-char stream nil nil)
    until (or (null ch) (char= ch #\Newline))))
