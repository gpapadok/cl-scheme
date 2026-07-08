(in-package #:cl-scheme/test)

;;; ------------------------------------------------------------------
;;; Parser tests
;;;
;;; Each test reads a Scheme source string via SCHEME-READ-FROM-STRING
;;; (or SCHEME-READ-ALL-FROM-STRING) and checks the resulting datum.
;;; ------------------------------------------------------------------

(defmacro ok-parse (string expected)
  "Assert that reading STRING produces a value EQUAL to EXPECTED."
  `(ok (equal (cl-scheme::scheme-read-from-string ,string) ,expected)))

(defmacro ok-parse-error (string)
  "Assert that reading STRING signals a scheme-read-error (or hits EOF)."
  `(ok (handler-case
           (progn (cl-scheme::scheme-read-from-string ,string) nil)
         (cl-scheme::scheme-read-error () t)
         (end-of-file () t))))

(deftest parser-booleans-test
  (testing "valid boolean literals"
    (ok-parse "#t" t)
    (ok-parse "#f" nil)
    (ok-parse "#true" t)
    (ok-parse "#false" nil)
    (ok-parse "#T" t)
    (ok-parse "#F" nil)
    (ok-parse "#TRUE" t)
    (ok-parse "#FALSE" nil))
  (testing "invalid boolean-like prefixes signal an error"
    (ok-parse-error "#trouble")
    (ok-parse-error "#foo")))

(deftest parser-numbers-test
  (testing "integers"
    (ok-parse "0" 0)
    (ok-parse "42" 42)
    (ok-parse "-7" -7)
    (ok-parse "+3" 3))
  (testing "floats"
    (ok (= 3.14 (cl-scheme::scheme-read-from-string "3.14")))
    (ok (= -0.5 (cl-scheme::scheme-read-from-string "-0.5"))))
  (testing "radix prefixes"
    (ok-parse "#b1010" 10)
    (ok-parse "#o17" 15)
    (ok-parse "#xff" 255)
    (ok-parse "#XFF" 255)
    (ok-parse "#d99" 99))
  (testing "invalid digit for radix signals an error"
    (ok-parse-error "#b12"))
  (testing "exactness prefixes"
    (ok (= 3 (cl-scheme::scheme-read-from-string "#e3.0")))
    (ok (rationalp (cl-scheme::scheme-read-from-string "#e3.0")))
    (ok (= 3 (cl-scheme::scheme-read-from-string "#i3")))
    (ok (floatp (cl-scheme::scheme-read-from-string "#i3"))))
  (testing "exactness combined with a nested radix prefix"
    (ok (= 255 (cl-scheme::scheme-read-from-string "#e#xff")))
    (ok (floatp (cl-scheme::scheme-read-from-string "#i#b1010")))))

(deftest parser-characters-test
  (testing "single characters"
    (ok-parse "#\\a" #\a)
    (ok-parse "#\\A" #\A)
    (ok-parse "#\\0" #\0))
  (testing "named characters"
    (ok-parse "#\\space" #\Space)
    (ok-parse "#\\newline" #\Newline)
    (ok-parse "#\\tab" #\Tab)))

(deftest parser-strings-test
  (testing "basic strings"
    (ok-parse "\"hello\"" "hello")
    (ok-parse "\"\"" ""))
  (testing "escape sequences"
    (ok-parse "\"a\\nb\"" (format nil "a~%b"))
    (ok-parse "\"a\\tb\"" (format nil "a~cb" #\Tab))
    (ok-parse "\"\\\"\"" "\"")
    (ok-parse "\"\\\\\"" "\\")))

(deftest parser-symbols-test
  (testing "symbols are folded to lowercase"
    (ok (string= "foo" (symbol-name (cl-scheme::scheme-read-from-string "foo"))))
    (ok (string= "foo" (symbol-name (cl-scheme::scheme-read-from-string "FOO"))))
    (ok (string= "foo" (symbol-name (cl-scheme::scheme-read-from-string "Foo")))))
  (testing "symbols with special characters"
    (ok (string= "set!" (symbol-name (cl-scheme::scheme-read-from-string "set!"))))
    (ok (string= "list->vector" (symbol-name (cl-scheme::scheme-read-from-string "list->vector")))))
  (testing "a symbol that starts with a dot"
    (ok (string= "..." (symbol-name (cl-scheme::scheme-read-from-string "..."))))))

(deftest parser-lists-test
  (testing "simple list"
    (ok-parse "(1 2 3)" '(1 2 3))
    (ok-parse "()" nil))
  (testing "nested lists"
    (ok-parse "(1 (2 3) 4)" '(1 (2 3) 4)))
  (testing "dotted pair"
    (ok-parse "(1 . 2)" '(1 . 2)))
  (testing "improper list"
    (ok-parse "(1 2 . 3)" '(1 2 . 3)))
  (testing "[ and ] behave like ( and ), not a vector"
    (ok-parse "[1 2 3]" '(1 2 3))
    (ok-parse "[1 [2 3] 4]" '(1 (2 3) 4)))
  (testing "unterminated list signals an error"
    (ok-parse-error "(1 2")))

(deftest parser-vectors-test
  (testing "vector literals"
    (ok (equalp #(1 2 3) (cl-scheme::scheme-read-from-string "#(1 2 3)")))
    (ok (equalp #() (cl-scheme::scheme-read-from-string "#()")))
    (ok (equalp #(1 #(2 3) 4) (cl-scheme::scheme-read-from-string "#(1 #(2 3) 4)")))))

(deftest parser-quote-test
  (testing "quote shorthand"
    (let ((result (cl-scheme::scheme-read-from-string "'foo")))
      (ok (string= "quote" (symbol-name (car result))))
      (ok (string= "foo" (symbol-name (cadr result))))))
  (testing "quasiquote shorthand"
    (let ((result (cl-scheme::scheme-read-from-string "`foo")))
      (ok (string= "quasiquote" (symbol-name (car result))))))
  (testing "unquote"
    (let ((result (cl-scheme::scheme-read-from-string ",foo")))
      (ok (string= "unquote" (symbol-name (car result))))))
  (testing "unquote-splicing"
    (let ((result (cl-scheme::scheme-read-from-string ",@foo")))
      (ok (string= "unquote-splicing" (symbol-name (car result)))))))

(deftest parser-comments-test
  (testing "line comments are skipped"
    (ok-parse (format nil "; a comment~%42") 42))
  (testing "block comments are skipped"
    (ok-parse "#| a comment |# 42" 42))
  (testing "nested block comments are skipped"
    (ok-parse "#| outer #| inner |# still outer |# 7" 7))
  (testing "datum comments skip the next whole datum"
    (ok-parse "#;(ignored stuff) 99" 99)
    (ok-parse "#;99 100" 100))
  (testing "comments do not produce spurious elements inside a list"
    (ok-parse "(1 #| c |# 2)" '(1 2))
    (ok-parse "(1 #;2 3)" '(1 3))))

(deftest parser-read-all-test
  (testing "read multiple forms"
    (ok (equal '(1 2 3) (cl-scheme::scheme-read-all-from-string "1 2 3")))
    (ok (equal nil (cl-scheme::scheme-read-all-from-string "")))
    (ok (equal nil (cl-scheme::scheme-read-all-from-string "#| just a comment |#")))))

(deftest parser-readtable-test
  (testing "a copied readtable can be customized without touching the default"
    (let ((custom (cl-scheme::copy-scheme-readtable cl-scheme::*scheme-readtable*)))
      (cl-scheme::set-scheme-macro-character
       custom #\$
       (lambda (stream char)
         (declare (ignore stream char))
         (cl-scheme::%scheme-symbol "dollar")))
      ;; The custom readtable treats $ as a macro character
      (ok (string= "dollar"
                   (symbol-name
                    (let ((cl-scheme::*scheme-readtable* custom))
                      (cl-scheme::scheme-read-from-string "$")))))
      ;; The default readtable is unaffected: $ is an ordinary symbol char
      (ok (null (cl-scheme::scheme-macro-character cl-scheme::*scheme-readtable* #\$)))
      (ok (string= "$" (symbol-name (cl-scheme::scheme-read-from-string "$")))))))
