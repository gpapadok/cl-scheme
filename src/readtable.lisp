(in-package #:cl-scheme)

;;; ============================================================
;;; Scheme readtable
;;;
;;; A first-class dispatch table for the Scheme reader, mirroring the
;;; way Common Lisp drives its reader from a readtable — but kept
;;; entirely separate from CL's own *readtable*, which this code never
;;; touches.
;;;
;;; A reader function has the lambda list (STREAM CHAR):
;;;   * CHAR is the macro (or dispatch sub-) character, already consumed.
;;;   * It returns the datum read, or no values — (values) — to signal
;;;     that it consumed a comment and produced nothing.
;;; ============================================================

(defvar *scheme-readtable* nil
  "The readtable consulted by the Scheme reader. Bound to the default
table once the reader is loaded; rebindable to customize reading.")

(defstruct (scheme-readtable (:copier nil))
  "Dispatch table for the Scheme reader."
  (macro-characters (make-hash-table :test 'eql))
  (dispatch-macro-characters (make-hash-table :test 'eql))
  (terminating-characters '()))

(defun scheme-macro-character (readtable char)
  "Return the reader function bound to CHAR in READTABLE, or NIL."
  (values (gethash char (scheme-readtable-macro-characters readtable))))

(defun set-scheme-macro-character (readtable char fn &optional non-terminating-p)
  "Bind CHAR to reader function FN in READTABLE. Unless NON-TERMINATING-P
is true, CHAR also terminates tokens (see DELIMITER-CHAR-P). Returns FN."
  (setf (gethash char (scheme-readtable-macro-characters readtable)) fn)
  (if non-terminating-p
      (setf (scheme-readtable-terminating-characters readtable)
            (remove char (scheme-readtable-terminating-characters readtable)))
      (pushnew char (scheme-readtable-terminating-characters readtable)))
  fn)

(defun scheme-dispatch-macro-character (readtable sub-char)
  "Return the reader function bound to SUB-CHAR (following '#'), or NIL."
  (values (gethash sub-char
                   (scheme-readtable-dispatch-macro-characters readtable))))

(defun set-scheme-dispatch-macro-character (readtable sub-char fn)
  "Bind SUB-CHAR (following '#') to reader function FN. Returns FN."
  (setf (gethash sub-char
                 (scheme-readtable-dispatch-macro-characters readtable))
        fn))

(defun %copy-hash-table (table)
  "Return a shallow copy of hash-table TABLE."
  (let ((copy (make-hash-table :test (hash-table-test table))))
    (maphash (lambda (k v) (setf (gethash k copy) v)) table)
    copy))

(defun copy-scheme-readtable (readtable)
  "Return a fresh copy of READTABLE that can be modified independently."
  (make-scheme-readtable
   :macro-characters
   (%copy-hash-table (scheme-readtable-macro-characters readtable))
   :dispatch-macro-characters
   (%copy-hash-table (scheme-readtable-dispatch-macro-characters readtable))
   :terminating-characters
   (copy-list (scheme-readtable-terminating-characters readtable))))
