;;;; parser-tests.lisp - Tests for parser
;;;; SPDX-License-Identifier: MIT

(in-package #:rewrite-cl/test)

(def-suite parser-tests
  :description "Tests for parser"
  :in rewrite-cl-tests)

(in-suite parser-tests)

;;; Basic parsing

(test parse-symbol
  "Test parsing a symbol."
  (let ((node (parse-string "foo")))
    (is (eql :symbol (node-tag node)))
    (is (eq 'foo (node-sexpr node)))
    (is (string= "foo" (node-string node)))))

(test parse-keyword
  "Test parsing a keyword."
  (let ((node (parse-string ":foo")))
    (is (eql :keyword (node-tag node)))
    (is (eql :foo (node-sexpr node)))))

(test parse-number
  "Test parsing a number."
  (let ((node (parse-string "42")))
    (is (member (node-tag node) '(:integer :number)))
    (is (= 42 (node-sexpr node)))))

(test parse-float
  "Test parsing a float."
  (let ((node (parse-string "3.14")))
    (is (typep (node-sexpr node) *read-default-float-format*))
    (is (= 3.14 (node-sexpr node)))))

(test parse-negative
  "Test parsing negative number."
  (let ((node (parse-string "-5")))
    (is (= -5 (node-sexpr node)))))

(defun parses-like-read-p (text)
  "True if TEXT parses to a value EQL to what READ-FROM-STRING returns.
Symbols are compared by name, since the parser and READ may not share one."
  (let ((ours (node-sexpr (parse-string text)))
        (theirs (read-from-string text)))
    (if (and (symbolp ours) (symbolp theirs))
        (string= ours theirs)
        (eql ours theirs))))

(test float-literals-match-read
  "Float values are the floats READ produces, not results rounded on the way."
  (dolist (text '("59.43484d-7" "17.10627d-13" "46.79309d+04" "0.1" "0.3d0"
                  "123456789012345678901234567890.5" "12e-3" "1.e5" "-0.0" "-0d0"
                  "1.5f0" "1.5s0" "1.5l0" "3.4028235e38"))
    (is (parses-like-read-p text) "~S parses to ~S, READ gives ~S"
        text (node-sexpr (parse-string text)) (read-from-string text))))

(test float-literals-at-the-ends-of-the-double-range
  "The least and most positive doubles parse, and to the right values."
  (dolist (text '("5d-324" "4.9406564584124654d-324" "1d-320" "2.5d-310"
                  "1d308" "1.7976931348623157d308"))
    (is (parses-like-read-p text) "~S parses to ~S, READ gives ~S"
        text (node-sexpr (parse-string text)) (read-from-string text))))

(test float-literal-with-a-huge-exponent-parses-quickly
  "An exponent far outside any float range underflows without building a
bignum of that many digits."
  (is (zerop (node-sexpr (parse-string "1e-999999999")))))

(test decimal-point-number-syntax
  "A trailing decimal point makes an integer, a leading one a float, and a
token that only starts like a number is a symbol."
  (dolist (text '("1." "-12." "+3." ".5" "-.5" "+.5" "1.5x" "1e" "1+" "1-" "-3/4"))
    (is (parses-like-read-p text) "~S parses to ~S, READ gives ~S"
        text (node-sexpr (parse-string text)) (read-from-string text)))
  (is (integerp (node-sexpr (parse-string "1."))))
  (is (eq :symbol (node-tag (parse-string "1.5x")))))

;;; String parsing

(test parse-string-simple
  "Test parsing a simple string."
  (let ((node (parse-string "\"hello\"")))
    (is (eql :string (node-tag node)))
    (is (string= "hello" (node-sexpr node)))
    (is (string= "\"hello\"" (node-string node)))))

(test parse-string-with-escape
  "Test parsing string with escaped quote."
  (let ((node (parse-string "\"hello \\\"world\\\"\"")))
    (is (string= "hello \"world\"" (node-sexpr node)))))

;;; List parsing

(test parse-empty-list
  "Test parsing empty list."
  (let ((node (parse-string "()")))
    (is (eql :list (node-tag node)))
    (is (null (node-sexpr node)))))

(test parse-simple-list
  "Test parsing simple list."
  (let ((node (parse-string "(a b c)")))
    (is (eql :list (node-tag node)))
    (is (equal '(a b c) (node-sexpr node)))))

(test parse-nested-list
  "Test parsing nested list."
  (let ((node (parse-string "(a (b c) d)")))
    (is (equal '(a (b c) d) (node-sexpr node)))))

;;; Whitespace and comments

(test parse-preserves-whitespace
  "Test that parser preserves whitespace."
  (let ((nodes (parse-string-all "(a   b)")))
    (is (= 1 (length nodes)))
    (let ((children (node-children (first nodes))))
      ;; Should have: a, spaces, b
      (is (>= (length children) 3)))))

(test parse-line-comment
  "Test parsing line comment."
  (let ((nodes (parse-string-all (format nil "; comment~%foo"))))
    (is (= 3 (length nodes)))  ; comment, newline, foo
    (is (eql :comment (node-tag (first nodes))))))

(test parse-block-comment
  "Test parsing block comment."
  (let ((node (parse-string "#| comment |#")))
    (is (eql :block-comment (node-tag node)))))

(test parse-nested-block-comment
  "Test parsing nested block comment."
  (let ((node (parse-string "#| outer #| inner |# outer |#")))
    (is (eql :block-comment (node-tag node)))
    (is (string= "#| outer #| inner |# outer |#" (node-string node)))))

;;; Quote syntax

(test parse-quote
  "Test parsing quote."
  (let ((node (parse-string "'foo")))
    (is (eql :quote (node-tag node)))
    (is (string= "'foo" (node-string node)))))

(test parse-backquote
  "Test parsing backquote."
  (let ((node (parse-string "`foo")))
    (is (eql :syntax-quote (node-tag node)))))

(test parse-unquote
  "Test parsing unquote."
  (let ((node (parse-string ",foo")))
    (is (eql :unquote (node-tag node)))))

(test parse-unquote-splicing
  "Test parsing unquote-splicing."
  (let ((node (parse-string ",@foo")))
    (is (eql :unquote-splicing (node-tag node)))))

;;; Reader macros

(test parse-function
  "Test parsing #'function."
  (let ((node (parse-string "#'car")))
    (is (eql :function (node-tag node)))
    (is (string= "#'car" (node-string node)))))

(test parse-vector
  "Test parsing #(vector)."
  (let ((node (parse-string "#(1 2 3)")))
    (is (eql :vector (node-tag node)))
    (is (equalp #(1 2 3) (node-sexpr node)))))

(test parse-character
  "Test parsing #\\char."
  (let ((node (parse-string "#\\x")))
    (is (eql :character (node-tag node)))
    (is (char= #\x (node-sexpr node)))))

(test parse-character-name
  "Test parsing #\\Space."
  (let ((node (parse-string "#\\Space")))
    (is (char= #\Space (node-sexpr node)))))

(test character-names-the-implementation-knows
  "Any name the implementation's reader accepts parses to the same character,
including names with digits, hyphens and underscores."
  (dolist (text '("#\\Bel" "#\\Vt" "#\\Sub" "#\\Delete" "#\\Altmode" "#\\Bell"
                  "#\\No-break_space" "#\\Latin_Small_Letter_E_With_Acute"))
    (let ((expected (ignore-errors (read-from-string text))))
      ;; Skip a name this implementation does not have.
      (when expected
        (is (eql expected (node-sexpr (parse-string text)))
            "~S parses to ~S, READ gives ~S"
            text (node-sexpr (parse-string text)) expected)))))

(test character-code-point-names
  "#\\U0041 and #\\U+41 name a character by code point."
  (dolist (text '("#\\U0041" "#\\u+41" "#\\U+41"))
    (is (eql #\A (node-sexpr (parse-string text))) "~S" text)))

(test character-name-does-not-split-the-form
  "A character name is one token; #\\U0041 used to parse as #\\U and 0041."
  (let ((children (remove-if-not #'node-sexpr-able-p
                                 (node-children (parse-string "(#\\U0041 x)")))))
    (is (= 2 (length children)))
    (is (eql #\A (node-sexpr (first children))))))

(test character-delimiters-and-unknown-names
  "A delimiter after #\\ is the character itself and also ends it; an
unknown name still signals INVALID-CHARACTER-NAME."
  (is (equal '(#\( #\)) (node-sexpr (parse-string "(#\\( #\\))"))))
  (is (equal '(#\a) (node-sexpr (parse-string "(#\\a)"))))
  (signals invalid-character-name (parse-string "#\\Nope")))

(defun parsed-char-code (text)
  "The code of the character TEXT parses to."
  (char-code (node-sexpr (parse-string text))))

(test character-names-from-other-implementations
  "Names Clozure CL and CMUCL accept parse, with the codes they give them,
when the running implementation does not know them."
  (loop for (text code) in '(("#\\PageUp" 11) ("#\\PageDown" 12) ("#\\Clear" 27)
                             ("#\\ForwardDelete" 127) ("#\\RET" 13) ("#\\SPC" 32)
                             ("#\\EOM" 25) ("#\\Is1" 31) ("#\\Is4" 28))
        ;; Skip a name this implementation already reads its own way.
        unless (ignore-errors (read-from-string text))
          do (is (= code (parsed-char-code text)) "~S" text)))

(test character-octal-and-decimal-codes
  "#\\012 is an octal code, as Clozure CL reads it, and #\\Code231 a decimal
one, as CLISP reads it.  A single digit is still that digit."
  (is (= 10 (parsed-char-code "#\\012")))
  (is (= 65 (parsed-char-code "#\\101")))
  (is (= 0 (parsed-char-code "#\\00")))
  (is (= 231 (parsed-char-code "#\\Code231")))
  (is (= 26 (parsed-char-code "#\\code26")))
  (is (char= #\0 (node-sexpr (parse-string "#\\0"))))
  (is (char= #\7 (node-sexpr (parse-string "#\\7"))))
  (signals invalid-character-name (parse-string "#\\019"))
  (signals invalid-character-name (parse-string "#\\Code"))
  (signals invalid-character-name (parse-string "#\\Code12x")))

(test octal-character-is-one-token
  "#\\012 is one character, not #\\0 followed by the integer 12."
  (let ((children (remove-if-not #'node-sexpr-able-p
                                 (node-children (parse-string "(#\\012 x)")))))
    (is (= 2 (length children)))
    (is (eql #\Newline (node-sexpr (first children))))))

(test parse-feature-positive
  "Test parsing #+feature."
  (let ((node (parse-string "#+sbcl foo")))
    (is (eql :feature-positive (node-tag node)))))

(test parse-feature-negative
  "Test parsing #-feature."
  (let ((node (parse-string "#-sbcl foo")))
    (is (eql :feature-negative (node-tag node)))))

(test parse-radix-binary
  "Test parsing #b binary."
  (let ((node (parse-string "#b101")))
    (is (= 5 (node-sexpr node)))))

(test parse-radix-hex
  "Test parsing #x hex."
  (let ((node (parse-string "#xFF")))
    (is (= 255 (node-sexpr node)))))

;;; Package-qualified symbols

(test parse-external-symbol
  "Test parsing pkg:sym."
  (let ((node (parse-string "cl:car")))
    (is (eq 'cl:car (node-sexpr node)))))

(defun package-symbol-names (package)
  "The names of the symbols present in PACKAGE."
  (let ((names '()))
    (do-symbols (symbol package)
      (when (eq (symbol-package symbol) (find-package package))
        (push (symbol-name symbol) names)))
    names))

(test parsing-does-not-intern
  "Parsing leaves packages as they were, for unqualified and qualified names."
  (let ((package (make-package "REWRITE-CL-TEST-PARSE-PROBE" :use '())))
    (unwind-protect
         (let ((*package* package))
           (parse-string "(zz-unqualified rewrite-cl-test-parse-probe::zz-qualified)")
           (is (null (package-symbol-names package))))
      (delete-package package))))

(test parsing-a-missing-symbol-in-a-locked-package
  "A missing symbol in COMMON-LISP, locked on SBCL, parses instead of
signalling, and is not added to the package."
  (let ((node (parse-string "(cl::rewrite-cl-test-no-such-symbol)")))
    (is (string= "REWRITE-CL-TEST-NO-SUCH-SYMBOL" (first (node-sexpr node))))
    (is (null (find-symbol "REWRITE-CL-TEST-NO-SUCH-SYMBOL" :cl)))))

(test new-symbol-names-are-eq-within-a-parse
  "A name with no existing symbol gives one stand-in symbol per parse, so
repeated occurrences are EQ, while existing symbols are found."
  (let ((form (node-sexpr (parse-string
                           "(zz-new zz-new no-such-package::zz-x no-such-package::zz-x cl:car nil)"))))
    (is (eq (first form) (second form)))
    (is (eq (third form) (fourth form)))
    (is (null (symbol-package (first form))))
    (is (eq 'cl:car (fifth form)))
    (is (null (sixth form)))
    (is (= 6 (length form)))))

(test stand-in-symbol-prints-as-its-name
  "A node made from a stand-in symbol prints the name it stands for, not #:NAME."
  (let ((symbol (node-sexpr (parse-string "zz-stand-in"))))
    (is (string= "ZZ-STAND-IN" (node-string (make-token-node symbol))))
    (is (string= "#:G" (node-string (make-token-node (make-symbol "G")))))))

;;; Complex expressions

(test parse-defun
  "Test parsing defun form."
  (let ((node (parse-string "(defun foo (x) (+ x 1))")))
    (is (eql :list (node-tag node)))
    (let ((sexp (node-sexpr node)))
      (is (eq 'defun (first sexp)))
      (is (eq 'foo (second sexp))))))

;;; Error cases

(test parse-unclosed-list
  "Test that unclosed list signals unexpected-eof."
  (signals unexpected-eof (parse-string "(foo bar"))
  (signals unexpected-eof (parse-string "(defun foo (x  (+ x 1"))
  (signals unexpected-eof (parse-string "(")))
