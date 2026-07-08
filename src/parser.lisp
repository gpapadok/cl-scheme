(in-package #:cl-scheme)

;;; ============================================================
;;; Scheme Reader / Parser
;;;
;;; A hand-written reader that turns a character stream into CL values
;;; matching the evaluator's expected AST.
;;;
;;; Design notes
;;; ------------
;;; * Character dispatch is driven by *SCHEME-READTABLE* (see
;;;   readtable.lisp), a structure separate from CL's *readtable*, which
;;;   this code never touches.
;;; * Reader functions follow the CL convention: the read loop consumes
;;;   the macro character, then calls the handler as (STREAM CHAR). A
;;;   handler returns the datum read, or no values — (values) — when it
;;;   consumed only a comment.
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
  "True if CH ends a token: whitespace, or a terminating macro character
in the current readtable."
  (or (whitespace-char-p ch)
      (member ch (scheme-readtable-terminating-characters *scheme-readtable*)
              :test #'char=)))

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

(defun %read-macro-char (stream ch)
  "CH is a macro character (with a handler in *scheme-readtable*) that
has NOT yet been consumed. Consume it and invoke its handler. Return
(values DATUM T) if it produced a datum, or (values NIL NIL) if it
produced none (a comment)."
  (read-char stream)
  (let* ((fn (scheme-macro-character *scheme-readtable* ch))
         (results (multiple-value-list (funcall fn stream ch))))
    (if results
        (values (first results) t)
        (values nil nil))))

(defun %scheme-read (stream eof-error-p eof-value)
  "Internal entry point: skip whitespace, then dispatch on the next
character via the readtable. Loops past comments, which produce no
datum."
  (loop
    (skip-whitespace stream)
    (let ((ch (peek-char nil stream nil nil)))
      (cond
        ((null ch)
         (return (if eof-error-p
                     (error 'end-of-file :stream stream)
                     eof-value)))
        ((scheme-macro-character *scheme-readtable* ch)
         (multiple-value-bind (datum foundp) (%read-macro-char stream ch)
           (when foundp (return datum))))
        (t
         (return (%read-atom stream)))))))

;;; ------------------------------------------------------------------
;;; Reader macros: quote family
;;; ------------------------------------------------------------------

(defun %read-quote (stream char)
  "Read a quote form. CHAR is #\\' (already consumed)."
  (declare (ignore char))
  (list (%scheme-symbol "quote")
        (%scheme-read stream t nil)))

(defun %read-quasiquote (stream char)
  "Read a quasiquote form. CHAR is #\\` (already consumed)."
  (declare (ignore char))
  (list (%scheme-symbol "quasiquote")
        (%scheme-read stream t nil)))

(defun %read-comma (stream char)
  "Read an unquote or unquote-splicing form. CHAR is #\\, (consumed)."
  (declare (ignore char))
  (let ((ch (peek-char nil stream nil nil)))
    (if (and ch (char= ch #\@))
        (progn
          (read-char stream)
          (list (%scheme-symbol "unquote-splicing")
                (%scheme-read stream t nil)))
        (list (%scheme-symbol "unquote")
              (%scheme-read stream t nil)))))

;;; ------------------------------------------------------------------
;;; Reader macros: comments
;;; ------------------------------------------------------------------

(defun %read-line-comment (stream char)
  "Skip a line comment. CHAR is #\\; (already consumed)."
  (declare (ignore char))
  (skip-line-comment stream)
  (values))

(defun %read-block-comment (stream sub)
  "Skip a #| ... |# block comment. SUB is #\\| (already consumed)."
  (declare (ignore sub))
  (skip-block-comment stream)
  (values))

(defun %read-datum-comment (stream sub)
  "Skip a #; datum comment by reading and discarding the next datum.
SUB is #\\; (already consumed)."
  (declare (ignore sub))
  (%scheme-read stream t nil)
  (values))

;;; ------------------------------------------------------------------
;;; Reader macros: hash dispatch
;;; ------------------------------------------------------------------

(defun %read-hash (stream char)
  "Reader for '#'. CHAR is #\\# (already consumed). Read the following
sub-character and dispatch it via the readtable's dispatch table.
Propagates the sub-handler's values, including none for comments."
  (declare (ignore char))
  (let* ((sub (read-char stream nil nil))
         (fn (and sub (scheme-dispatch-macro-character *scheme-readtable* sub))))
    (if fn
        (funcall fn stream sub)
        (read-error "Unknown # prefix: #~a" (or sub "EOF")))))

(defun %read-hash-boolean (stream sub)
  "Read a boolean literal. SUB is one of t/T/f/F (already consumed);
the rest of the literal word follows."
  (let ((word (concatenate 'string (string sub)
                           (%read-identifier-chars stream))))
    (cond
      ((member word '("t" "true") :test #'string-equal) t)
      ((member word '("f" "false") :test #'string-equal) nil)
      (t (read-error "Invalid boolean literal: #~a" word)))))

(defun %read-vector (stream sub)
  "Read a vector literal #( ... ). SUB is #\\( (already consumed)."
  (declare (ignore sub))
  (coerce (%read-list stream #\() 'vector))

(defun %read-radix-number (stream sub)
  "Read a radix-prefixed number. SUB is one of b/o/d/x (consumed)."
  (%read-prefixed-number stream (ecase (char-downcase sub)
                                  (#\b 2) (#\o 8) (#\d 10) (#\x 16))))

(defun %read-exact (stream sub)
  "Read an exactness-prefixed number. SUB is e or i (consumed)."
  (%read-exact-number stream (char-equal sub #\e)))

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
                        (%read-hash stream #\#))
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

(defun %read-character (stream sub)
  "Read a Scheme character literal. SUB is #\\\\ (already consumed)."
  (declare (ignore sub))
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

;;; ------------------------------------------------------------------
;;; Strings
;;; ------------------------------------------------------------------

(defparameter *string-escapes*
  '((#\n . #\Newline)
    (#\t . #\Tab)
    (#\r . #\Return)
    (#\a . #\Bell)
    (#\b . #\Backspace)
    (#\0 . #\Null))
  "Mapping from string escape characters to the characters they expand to.
Any escape not present here expands to itself.")

(defun %read-string (stream char)
  "Read a string literal. CHAR is the opening #\\\" (already consumed)."
  (declare (ignore char))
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

;;; ------------------------------------------------------------------
;;; Lists and dotted pairs
;;; ------------------------------------------------------------------

(defun %read-list (stream open-char)
  "Read a list. OPEN-CHAR is the opening ( or [ (already consumed).
Returns a proper or improper list, closed by the matching ) or ]."
  (let ((close-char (ecase open-char (#\( #\)) (#\[ #\])))
        (elems nil))
    (loop
      (skip-whitespace stream)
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
                  (%expect-close stream close-char)
                  (return (nconc (nreverse elems) cdr-val))))
               (t
                (let* ((rest (%read-identifier-chars stream))
                       (token (concatenate 'string "." rest)))
                  (push (%parse-atom token) elems))))))
          ((scheme-macro-character *scheme-readtable* ch)
           (multiple-value-bind (datum foundp) (%read-macro-char stream ch)
             (when foundp (push datum elems))))
          (t
           (push (%read-atom stream) elems)))))))

(defun %expect-close (stream close-char)
  "After a dotted-pair cdr, skip trailing whitespace and comments and
require CLOSE-CHAR; signal an error on any further datum or EOF."
  (loop
    (skip-whitespace stream)
    (let ((ch (peek-char nil stream nil nil)))
      (cond
        ((null ch)
         (read-error "Expected ~c after cdr in dotted pair, got EOF"
                     close-char))
        ((char= ch close-char)
         (read-char stream)
         (return))
        ((scheme-macro-character *scheme-readtable* ch)
         (multiple-value-bind (datum foundp) (%read-macro-char stream ch)
           (declare (ignore datum))
           (when foundp
             (read-error "Expected ~c after cdr in dotted pair"
                         close-char))))
        (t
         (read-error "Expected ~c after cdr in dotted pair, got ~a"
                     close-char ch))))))

(defun %read-unexpected-closer (stream char)
  "Signal an error for an unexpected closing delimiter."
  (declare (ignore stream))
  (read-error "Unexpected closing delimiter: ~c" char))

;;; ------------------------------------------------------------------
;;; Atoms
;;; ------------------------------------------------------------------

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

;;; ------------------------------------------------------------------
;;; Default readtable
;;; ------------------------------------------------------------------

(defun make-default-scheme-readtable ()
  "Build the default Scheme readtable with all standard reader macros."
  (let ((rt (make-scheme-readtable)))
    ;; Terminating macro characters
    (set-scheme-macro-character rt #\( #'%read-list)
    (set-scheme-macro-character rt #\[ #'%read-list)
    (set-scheme-macro-character rt #\) #'%read-unexpected-closer)
    (set-scheme-macro-character rt #\] #'%read-unexpected-closer)
    (set-scheme-macro-character rt #\" #'%read-string)
    (set-scheme-macro-character rt #\; #'%read-line-comment)
    (set-scheme-macro-character rt #\, #'%read-comma)
    ;; Non-terminating macro characters
    (set-scheme-macro-character rt #\# #'%read-hash t)
    (set-scheme-macro-character rt #\' #'%read-quote t)
    (set-scheme-macro-character rt #\` #'%read-quasiquote t)
    ;; Dispatch (#) sub-characters
    (set-scheme-dispatch-macro-character rt #\\ #'%read-character)
    (set-scheme-dispatch-macro-character rt #\( #'%read-vector)
    (dolist (c '(#\t #\T #\f #\F))
      (set-scheme-dispatch-macro-character rt c #'%read-hash-boolean))
    (dolist (c '(#\b #\B #\o #\O #\d #\D #\x #\X))
      (set-scheme-dispatch-macro-character rt c #'%read-radix-number))
    (dolist (c '(#\e #\E #\i #\I))
      (set-scheme-dispatch-macro-character rt c #'%read-exact))
    (set-scheme-dispatch-macro-character rt #\| #'%read-block-comment)
    (set-scheme-dispatch-macro-character rt #\; #'%read-datum-comment)
    rt))

(setf *scheme-readtable* (make-default-scheme-readtable))
