;;;; character.lisp - Parse character literals
;;;; SPDX-License-Identifier: MIT

(in-package #:rewrite-cl.parser)

(defun parse-character (reader pos)
  "Parse a character literal #\\x or #\\Name.
Called after # is consumed, \\ is next."
  (reader-read reader)  ; consume \\
  (let ((source-text
          (with-output-to-string (out)
            (write-string "#\\" out)
            ;; Read character or character name
            (let ((first-char (reader-read reader)))
              (unless first-char
                (error 'unexpected-eof
                       :line (pos-line pos)
                       :column (pos-column pos)
                       :message "Expected character after #\\"))
              (write-char first-char out)
              ;; The first character is taken whatever it is, so #\( and
              ;; #\Space both work.  Like the reader, a name then runs to
              ;; the next token delimiter: #\No-break_space, #\U+41.
              (loop for char = (reader-peek reader)
                    while (and char (token-constituent-p char))
                    do (write-char (reader-read reader) out))))))
    (make-character-node (char-source-to-value source-text pos)
                         source-text
                         pos)))

(defun unicode-escape-char (name)
  "Return the character NAME spells as U+hex or Uhex (#\\U+41, #\\U0041), or NIL."
  (when (and (> (length name) 1) (char-equal (char name 0) #\U))
    (code-in-radix-char name (if (char= (char name 1) #\+) 2 1) 16)))

(defparameter *fallback-character-names*
  '(;; Names the standard requires or suggests, and common ASCII names.
    ("Newline" . 10) ("Linefeed" . 10) ("Return" . 13) ("Space" . 32)
    ("Tab" . 9) ("Page" . 12) ("Backspace" . 8) ("Rubout" . 127)
    ("Nul" . 0) ("Null" . 0) ("Escape" . 27) ("Esc" . 27) ("Bell" . 7)
    ;; Clozure CL (level-1/l1-reader.lisp)
    ("PageUp" . 11) ("PageDown" . 12) ("Clear" . 27) ("ForwardDelete" . 127)
    ;; CMUCL (code/char.lisp)
    ("Ret" . 13) ("Spc" . 32) ("Eom" . 25)
    ("Is1" . 31) ("Is2" . 30) ("Is3" . 29) ("Is4" . 28))
  "Character names some implementation accepts, with the code it gives them.
Used only for a name the running implementation's NAME-CHAR does not know,
so that source written for another implementation still parses.  A name
the running implementation does know keeps its meaning there: on SBCL,
#\\Bell is U+1F514, not code 7.")

(defun fallback-name-char (name)
  "Return the character for NAME from *FALLBACK-CHARACTER-NAMES*, or NIL."
  (let ((entry (assoc name *fallback-character-names* :test #'string-equal)))
    (when entry
      (code-char (cdr entry)))))

(defun code-in-radix-char (name start radix)
  "Return the character whose code is spelled from START of NAME in RADIX,
or NIL if that part of NAME is empty, has other characters, or is too big."
  (when (and (< start (length name))
             (every (lambda (c) (digit-char-p c radix)) (subseq name start)))
    (let ((code (parse-integer name :start start :radix radix)))
      (when (< code char-code-limit)
        (code-char code)))))

(defun octal-code-char (name)
  "Return the character NAME spells as an octal code, as Clozure CL reads
#\\012 (Newline) and #\\101 (A), or NIL."
  (code-in-radix-char name 0 8))

(defun decimal-code-char (name)
  "Return the character NAME spells as CodeN with N in decimal, as CLISP
reads #\\Code231, or NIL."
  (when (and (> (length name) 4) (string-equal name "Code" :end1 4))
    (code-in-radix-char name 4 10)))

(defun char-source-to-value (source-text &optional pos)
  "Convert character source text #\\... to character value.
A name is looked up with NAME-CHAR, as the reader does, so the result is the
character READ gives on this implementation.  A name it does not know is
tried against the syntaxes and names other implementations accept, so source
written for them parses too."
  (let ((name (subseq source-text 2)))
    (or (and (= (length name) 1) (char name 0))
        (name-char name)
        (unicode-escape-char name)
        (fallback-name-char name)
        (octal-code-char name)
        (decimal-code-char name)
        (error 'invalid-character-name
               :name name
               :line (when pos (pos-line pos))
               :column (when pos (pos-column pos))
               :message (format nil "Invalid character name: ~A" name)))))
