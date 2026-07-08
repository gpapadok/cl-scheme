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
  (%scheme-read stream eof-error-p eof-value))

(defun scheme-read-from-string (string &optional (eof-error-p t) eof-value)
  "Read one Scheme datum from STRING."
  (with-input-from-string (stream string)
    (scheme-read stream eof-error-p eof-value)))

(defun scheme-read-all (stream)
  "Read all Scheme datums from STREAM, returning them as a list."
  (let ((eof (list nil)))
    (loop for datum = (scheme-read stream nil eof)
          until (eq datum eof)
          collect datum)))

(defun scheme-read-all-from-string (string)
  "Read all Scheme datums from STRING, returning them as a list."
  (with-input-from-string (stream string)
    (scheme-read-all stream)))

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

(defun skip-block-comment (stream)
  "Skip a #| ... |# block comment (nesting supported)."
  (let ((depth 1))
    (loop
      for ch = (read-char stream nil nil)
      while (and ch (> depth 0))
      do (cond
           ((and (char= ch #\|)
                 (char= (peek-char nil stream nil #\Nul) #\#))
            (read-char stream)
            (decf depth))
           ((and (char= ch #\#)
                 (char= (peek-char nil stream nil #\Nul) #\|))
            (read-char stream)
            (incf depth)))
      finally (when (> depth 0)
                (read-error "Unterminated block comment")))))


;;; ------------------------------------------------------------------
;;; Core dispatch
;;; ------------------------------------------------------------------

(defun %skip-whitespace-and-comments (stream)
  "Skip whitespace and line comments. Returns when a non-whitespace,
non-comment character is found, or EOF is reached."
  (loop
    (skip-whitespace stream)
    (let ((ch (peek-char nil stream nil nil)))
      (cond
        ((null ch)
         (return))
        ((char= ch #\;)
         (read-char stream)
         (skip-line-comment stream))
        (t
         (return))))))

(defparameter *comment-marker* (list :comment)
  "Unique marker returned by %READ-HASH for block/datum comments,
signaling that no datum was produced and reading should continue.")

(defun %scheme-read (stream eof-error-p eof-value)
  "Internal entry point: skip whitespace/comments, then dispatch on next
char. Loops past block/datum comments, which produce no datum."
  (loop
    (%skip-whitespace-and-comments stream)
    (let ((ch (peek-char nil stream nil nil)))
      (if (null ch)
          (return (if eof-error-p
                      (error 'end-of-file :stream stream)
                      eof-value))
          (let ((result (case ch
                          (#\# (%read-hash stream))
                          (#\' (%read-quote stream))
                          (#\` (%read-quasiquote stream))
                          (#\, (%read-comma stream))
                          (#\" (%read-string stream))
                          (#\( (%read-list stream #\)))
                          (#\[ (%read-list stream #\]))
                          ((#\) #\]) (%read-unexpected-closer stream))
                          (t (%read-atom stream)))))
            (unless (eq result *comment-marker*)
              (return result)))))))

(defun %read-line-comment (stream)
  "Consume a line comment from STREAM."
  (read-char stream)
  (skip-line-comment stream))

(defun %read-hash (stream)
  "Consume '#' and parse a hash-prefixed datum from STREAM."
  (read-char stream)
  (let ((ch (peek-char nil stream nil nil)))
    (case ch
      (#\| (read-char stream) (skip-block-comment stream) *comment-marker*)
      (#\; (read-char stream) (%scheme-read stream t nil) *comment-marker*)
      (t (%read-hash-prefix stream ch)))))

(defun %read-hash-prefix (stream ch2)
  "Parse a hash-prefixed datum from STREAM. CH2 is the character right
after '#', not yet consumed."
  (case ch2
    ((#\t #\T)
     (let ((word (%read-identifier-chars stream)))
       (unless (member word '("t" "true") :test #'string-equal)
         (read-error "Invalid boolean literal: #~a" word)))
     t)
    ((#\f #\F)
     (let ((word (%read-identifier-chars stream)))
       (unless (member word '("f" "false") :test #'string-equal)
         (read-error "Invalid boolean literal: #~a" word)))
     nil)
    (#\\
     (read-char stream)
     (%read-character stream))
    (#\(
     (coerce (%read-list stream #\)) 'vector))
    ((#\b #\B)
     (read-char stream)
     (%read-prefixed-number stream 2))
    ((#\o #\O)
     (read-char stream)
     (%read-prefixed-number stream 8))
    ((#\d #\D)
     (read-char stream)
     (%read-prefixed-number stream 10))
    ((#\x #\X)
     (read-char stream)
     (%read-prefixed-number stream 16))
    ((#\e #\E)
     (read-char stream)
     (%read-exact-number stream t))
    ((#\i #\I)
     (read-char stream)
     (%read-exact-number stream nil))
    (t
     (read-error "Unknown # prefix: #~a" (or ch2 "EOF")))))

(defun %read-prefixed-number (stream radix)
  "Read a number token from STREAM after a radix prefix (#b, #o, #d, #x)."
  (let ((token (%read-identifier-chars stream)))
    (or (%try-parse-number token radix)
        (read-error "Invalid number literal: #~a~a"
                    (ecase radix (2 "b") (8 "o") (10 "d") (16 "x"))
                    token))))

(defun %read-exact-number (stream exactp)
  "Read a number from STREAM after an exactness prefix (#e or #i),
optionally followed by a radix prefix (#b, #o, #d, #x)."
  (let ((num (if (eql (peek-char nil stream nil nil) #\#)
                 (progn (read-char stream)
                        (%read-hash-prefix stream (peek-char nil stream nil nil)))
                 (%read-prefixed-number stream 10))))
    (if exactp
        (rationalize num)
        (float num 1.0d0))))

;;; ------------------------------------------------------------------
;;; Character literals
;;; ------------------------------------------------------------------

(defparameter *named-characters*
  '(("space"     . #\Space)
    ("newline"   . #\Newline)
    ("tab"       . #\Tab)
    ("return"    . #\Return)
    ("backspace" . #\Backspace)
    ("delete"    . #\Rubout)
    ("rubout"    . #\Rubout)
    ("escape"    . #\Escape)
    ("altmode"   . #\Escape)
    ("page"      . #\Page)
    ("null"      . #\Null)
    ("nul"       . #\Null))
  "Mapping from Scheme named character literals to their characters.")

(defun %read-character (stream)
  "Read a Scheme character literal from STREAM, called after '#\\' has
been consumed."
  (let ((ch (read-char stream nil nil)))
    (when (null ch)
      (read-error "Unexpected EOF after #\\"))
    (let ((next (peek-char nil stream nil nil)))
      (if (and (alpha-char-p ch) next (alpha-char-p next))
          (let* ((name (concatenate 'string (string ch)
                                     (%read-identifier-chars stream)))
                 (entry (assoc (string-downcase name) *named-characters*
                                :test #'string=)))
            (if entry
                (cdr entry)
                (read-error "Unknown character name: ~a" name)))
          ch))))

(defun %read-quote (stream)
  "Read a quote form from STREAM."
  (read-char stream)
  (list (%scheme-symbol "quote")
        (%scheme-read stream t nil)))

(defun %read-quasiquote (stream)
  "Read a quasiquote form from STREAM."
  (read-char stream)
  (list (%scheme-symbol "quasiquote")
        (%scheme-read stream t nil)))

(defun %read-comma (stream)
  "Read an unquote or unquote-splicing form from STREAM."
  (read-char stream)
  (let ((ch (peek-char nil stream nil nil)))
    (if (and ch (char= ch #\@))
        (progn
          (read-char stream)
          (list (%scheme-symbol "unquote-splicing")
                (%scheme-read stream t nil)))
        (list (%scheme-symbol "unquote")
              (%scheme-read stream t nil)))))

(defparameter *string-escapes*
  '((#\n . #\Newline)
    (#\t . #\Tab)
    (#\r . #\Return)
    (#\a . #\Bell)
    (#\b . #\Backspace)
    (#\0 . #\Null))
  "Mapping from string escape characters to the characters they expand to.
Any escape not present here expands to itself.")

(defun %read-string (stream)
  "Read a string literal from STREAM. Consumes the opening '\"'."
  (read-char stream)
  (with-output-to-string (buf)
    (loop
      (let ((ch (read-char stream nil nil)))
        (when (null ch)
          (read-error "Unexpected EOF inside string literal"))
        (cond
          ((char= ch #\\)
           (let ((escaped (read-char stream nil nil)))
             (when (null escaped)
               (read-error "Unexpected EOF inside string escape"))
             (write-char
              (or (cdr (assoc escaped *string-escapes*)) escaped)
              buf)))
          ((char= ch #\")
           (return))
          (t
           (write-char ch buf)))))))

(defun %read-list (stream close-char)
  "Read a list from STREAM. Consumes the opening '(' or '['.
CLOSE-CHAR is the matching ')' or ']'."
  (read-char stream)
  (let ((elems nil))
    (loop
      (%skip-whitespace-and-comments stream)
      (let ((ch (peek-char nil stream nil nil)))
        (cond
          ((null ch)
           (read-error "Unterminated list"))
          ((char= ch close-char)
           (read-char stream)
           (return (nreverse elems)))
          ((char= ch #\.)
           (read-char stream)
           (let ((next (peek-char nil stream nil nil)))
             (cond
               ((or (null next) (delimiter-char-p next))
                (let ((cdr-val (%scheme-read stream t nil)))
                  (%skip-whitespace-and-comments stream)
                  (let ((closing (read-char stream nil nil)))
                    (unless (and closing (char= closing close-char))
                      (read-error "Expected ~c after cdr in dotted pair, got ~a"
                                  close-char closing)))
                  (return (nconc (nreverse elems) cdr-val))))
               (t
                (let* ((rest (%read-identifier-chars stream))
                       (token (concatenate 'string "." rest)))
                  (push (%parse-atom token) elems))))))
          (t
           (push (%scheme-read stream t nil) elems)))))))

(defun %read-unexpected-closer (stream)
  "Signal an error for an unexpected closing delimiter."
  (let ((ch (peek-char nil stream nil nil)))
    (read-error "Unexpected closing delimiter: ~c" ch)))

(defun %read-identifier-chars (stream)
  "Read consecutive non-delimiter characters from STREAM."
  (with-output-to-string (buf)
    (loop
      (let ((ch (peek-char nil stream nil nil)))
        (when (or (null ch) (delimiter-char-p ch))
          (return))
        (write-char (read-char stream) buf)))))

(defun %read-atom (stream)
  "Read an atom (symbol or number) from STREAM."
  (funcall (compose #'%parse-atom #'%read-identifier-chars) stream))

(defun %scheme-symbol (name)
  "Intern NAME as a symbol in the cl-scheme package, preserving case."
  (intern name '#:cl-scheme))

(defun %parse-atom (token)
  "Parse a raw token string into a Scheme value."
  (or (%try-parse-number token 10)
      (%scheme-symbol (string-downcase token))))

(defun %try-parse-number (token radix)
  "Attempt to parse TOKEN as a number in the given RADIX.
Returns the number, or NIL if it doesn't parse."
  ;; cl:parse-integer handles +/- sign, returns nil on failure
  (or
   ;; Integer
   (handler-case
       (let ((n (parse-integer token :radix radix :junk-allowed nil)))
         n)
     (error () nil))
   ;; Float / rational — only for base 10
   (when (= radix 10)
     (handler-case
         (let ((*read-base* 10)
               (*read-eval* nil))
           (let ((val (cl:read-from-string token nil nil)))
             (when (numberp val)
               val)))
       (error () nil)))))
