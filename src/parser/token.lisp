;;;; token.lisp - Parse tokens (symbols, numbers, keywords)
;;;; SPDX-License-Identifier: MIT

(in-package #:rewrite-cl.parser)

(defun parse-token (reader)
  "Parse a token: symbol, keyword, or number."
  (let* ((pos (reader-position reader))
         (text (read-token-string reader)))
    (make-token-node (token-string-to-value text reader) text pos)))

(defun read-token-string (reader)
  "Read a token string, handling escape characters."
  (with-output-to-string (out)
    (loop for char = (reader-peek reader)
          while (and char (token-constituent-p char))
          do (cond
               ;; Escape: single character escape
               ((char= char #\\)
                (write-char (reader-read reader) out)
                (let ((next (reader-read reader)))
                  (when next (write-char next out))))
               ;; Multiple escape: |...|
               ((char= char #\|)
                (write-char (reader-read reader) out)
                (let ((terminated nil))
                  (loop for c = (reader-read reader)
                        while c
                        do (cond
                             ((char= c #\|)
                              (setf terminated t)
                              (loop-finish))
                             ((char= c #\\)
                              (write-char c out)
                              (let ((escaped (reader-read reader)))
                                (when escaped (write-char escaped out))))
                             (t
                              (write-char c out))))
                  (unless terminated
                    (error 'unexpected-eof
                           :message "Unterminated | escape in token"))
                  (write-char #\| out)))
               (t
                (write-char (reader-read reader) out))))))

(defun token-constituent-p (char)
  "Return T if CHAR can be part of a token."
  (not (or (whitespace-or-newline-p char)
           (member char '(#\( #\) #\' #\` #\, #\; #\")))))

(defun existing-or-stand-in-symbol (name package package-name reader)
  "Return the symbol named NAME accessible in PACKAGE, without interning.
If PACKAGE is NIL or has no such symbol, return a stand-in symbol, made once
per READER for PACKAGE-NAME and NAME so that repeated occurrences are EQ.
Parsing therefore never changes a package, and a locked package is no
obstacle."
  (multiple-value-bind (symbol status)
      (if package (find-symbol name package) (values nil nil))
    (cond
      (status symbol)
      ((null reader) (make-stand-in-symbol name))
      (t (let ((key (cons package-name name))
               (table (reader-stand-ins reader)))
           (or (gethash key table)
               (setf (gethash key table) (make-stand-in-symbol name))))))))

(defun unqualified-symbol (name reader)
  "Return the symbol NAME names in *PACKAGE*, without interning it."
  (existing-or-stand-in-symbol name *package* (package-name *package*) reader))

(defun token-string-to-value (string &optional reader)
  "Convert a token string to its Lisp value without using READ.
Symbols are looked up, not interned; see EXISTING-OR-STAND-IN-SYMBOL.
READER, if given, scopes the stand-in symbols to one parse."
  (cond
    ;; Empty string - shouldn't happen but handle it
    ((zerop (length string))
     (unqualified-symbol "" reader))
    ;; Keyword - starts with :
    ((char= (char string 0) #\:)
     (intern (normalize-symbol-name (subseq string 1)) :keyword))
    (t
     ;; Try to parse as number first
     (or (parse-number-string string)
         ;; Package-qualified symbol
         (if (position #\: string)
             (parse-qualified-symbol string reader)
             ;; Plain symbol in current package
             (unqualified-symbol (normalize-symbol-name string) reader))))))

(defun normalize-symbol-name (string)
  "Normalize symbol name: handle escapes and case."
  (let ((result (make-array (length string) :element-type 'character
                            :fill-pointer 0 :adjustable t))
        (i 0)
        (len (length string))
        (in-escape nil))
    (loop while (< i len)
          for char = (char string i)
          do (cond
               ;; Single escape - next char is literal
               ((and (not in-escape) (char= char #\\))
                (incf i)
                (when (< i len)
                  (vector-push-extend (char string i) result)))
               ;; Multiple escape toggle
               ((char= char #\|)
                (setf in-escape (not in-escape)))
               ;; Inside multiple escape - literal
               (in-escape
                (vector-push-extend char result))
               ;; Normal - upcase
               (t
                (vector-push-extend (char-upcase char) result)))
             (incf i))
    (coerce result 'string)))

(defun digit-run-end (string start)
  "Return the index just past the run of decimal digits in STRING at START."
  (or (position-if-not #'digit-char-p string :start start) (length string)))

(defun digits-value (string start end)
  "Return the integer spelled by the decimal digits of STRING from START to END."
  (if (< start end) (parse-integer string :start start :end end) 0))

(defun parse-number-string (string)
  "Parse STRING as a decimal number in standard reader syntax.
Returns the number, or NIL if STRING does not have the syntax of a number,
in which case it is a symbol."
  (let* ((len (length string))
         (start (if (and (plusp len) (find (char string 0) "+-")) 1 0))
         (negative (and (= start 1) (char= (char string 0) #\-)))
         (int-end (digit-run-end string start)))
    (cond
      ;; Integer: digits
      ((and (> int-end start) (= int-end len))
       (let ((n (digits-value string start int-end)))
         (if negative (- n) n)))
      ;; Ratio: digits/digits
      ((and (> int-end start) (char= (char string int-end) #\/))
       (let ((denom-end (digit-run-end string (1+ int-end))))
         (when (and (> denom-end (1+ int-end)) (= denom-end len))
           (let ((n (/ (digits-value string start int-end)
                       (digits-value string (1+ int-end) len))))
             (if negative (- n) n)))))
      (t
       (parse-decimal-string string start int-end negative)))))

(defun float-format-for-marker (char)
  "Return the float type named by exponent marker CHAR."
  (ecase (char-upcase char)
    (#\E *read-default-float-format*)
    (#\D 'double-float)
    (#\F 'single-float)
    (#\S 'short-float)
    (#\L 'long-float)))

(defconstant +max-decimal-scale+ 10000
  "Bound on the power of ten applied to a float literal's digits.  Well past
the range of any float format, it keeps a literal such as 1e999999999 from
building an enormous integer.")

(defun parse-decimal-string (string start int-end negative)
  "Parse the rest of a decimal integer (1.) or a float in STRING.
START is just past any sign and INT-END just past the leading digits.
Returns the number, or NIL if STRING is not one.

The value is computed exactly as an integer times a power of ten and
converted to a float once, so it is the float READ produces."
  (let* ((len (length string))
         (int-digits (- int-end start))
         (pos int-end)
         (frac-start pos)
         (frac-end pos)
         (dot nil)
         (float-type *read-default-float-format*)
         (exponent 0))
    ;; Decimal point and fraction digits
    (when (and (< pos len) (char= (char string pos) #\.))
      (setf dot t
            frac-start (1+ pos)
            frac-end (digit-run-end string frac-start)
            pos frac-end))
    (let ((frac-digits (- frac-end frac-start)))
      ;; Decimal integer: digits followed by a decimal point
      (when (and dot (= pos len) (plusp int-digits) (zerop frac-digits))
        (let ((n (digits-value string start int-end)))
          (return-from parse-decimal-string (if negative (- n) n))))
      ;; Exponent: marker, optional sign, at least one digit
      (when (and (< pos len) (find (char string pos) "EeDdFfSsLl"))
        (setf float-type (float-format-for-marker (char string pos)))
        (incf pos)
        (let ((exp-negative nil))
          (when (and (< pos len) (find (char string pos) "+-"))
            (setf exp-negative (char= (char string pos) #\-))
            (incf pos))
          (let ((exp-end (digit-run-end string pos)))
            (when (= exp-end pos)
              (return-from parse-decimal-string nil))
            (setf exponent (digits-value string pos exp-end)
                  pos exp-end)
            (when exp-negative (setf exponent (- exponent))))))
      ;; The whole token must be consumed, there must be a digit, and a
      ;; float without fraction digits needs an exponent.
      (unless (and (= pos len)
                   (plusp (+ int-digits frac-digits))
                   (or (plusp frac-digits) (/= pos frac-end) (not dot))
                   (or dot (/= pos int-end)))
        (return-from parse-decimal-string nil))
      (let* ((mantissa (+ (* (digits-value string start int-end)
                             (expt 10 frac-digits))
                          (digits-value string frac-start frac-end)))
             (scale (max (- +max-decimal-scale+)
                         (min +max-decimal-scale+ (- exponent frac-digits))))
             (value (float (* mantissa (expt 10 scale))
                           (coerce 0 float-type))))
        (if negative (- value) value)))))

(defun parse-qualified-symbol (string &optional reader)
  "Parse a package-qualified symbol like PKG:SYM or PKG::SYM.
The symbol is looked up, not interned: with a single colon an internal
symbol is accepted too, and a missing package or symbol gives a stand-in."
  (let* ((colon-pos (position #\: string))
         (double-colon (and colon-pos
                            (< (1+ colon-pos) (length string))
                            (char= (char string (1+ colon-pos)) #\:)))
         (pkg-name (subseq string 0 colon-pos))
         (sym-start (if double-colon (+ colon-pos 2) (1+ colon-pos)))
         (sym-name (normalize-symbol-name (subseq string sym-start)))
         (normalized-pkg-name (normalize-symbol-name pkg-name))
         (pkg (find-package normalized-pkg-name)))
    (existing-or-stand-in-symbol sym-name pkg
                                 (if pkg (package-name pkg) normalized-pkg-name)
                                 reader)))

;;; Keyword parsing

(defun parse-keyword (reader)
  "Parse a keyword starting with colon."
  (let* ((pos (reader-position reader))
         (text (read-token-string reader)))
    (make-token-node (token-string-to-value text reader) text pos)))
