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
    (let* ((start (if (char= (char name 1) #\+) 2 1))
           (code (and (< start (length name))
                      (every (lambda (c) (digit-char-p c 16)) (subseq name start))
                      (parse-integer name :start start :radix 16))))
      (when (and code (< code char-code-limit))
        (code-char code)))))

(defun standard-name-char (name)
  "Return the character for one of a few common names, or NIL.  Used only
when the implementation's NAME-CHAR does not know NAME."
  (cond
    ((string-equal name "Newline") #\Newline)
    ((string-equal name "Linefeed") #\Linefeed)
    ((string-equal name "Return") #\Return)
    ((string-equal name "Space") #\Space)
    ((string-equal name "Tab") #\Tab)
    ((string-equal name "Page") #\Page)
    ((string-equal name "Backspace") #\Backspace)
    ((string-equal name "Rubout") #\Rubout)
    ((string-equal name "Nul") (code-char 0))
    ((string-equal name "Null") (code-char 0))
    ((string-equal name "Escape") (code-char 27))
    ((string-equal name "Esc") (code-char 27))
    ((string-equal name "Bell") (code-char 7))))

(defun char-source-to-value (source-text &optional pos)
  "Convert character source text #\\... to character value.
A name is looked up with NAME-CHAR, as the reader does, so the result is the
character READ gives on this implementation."
  (let ((name (subseq source-text 2)))
    (or (and (= (length name) 1) (char name 0))
        (name-char name)
        (unicode-escape-char name)
        (standard-name-char name)
        (error 'invalid-character-name
               :name name
               :line (when pos (pos-line pos))
               :column (when pos (pos-column pos))
               :message (format nil "Invalid character name: ~A" name)))))
