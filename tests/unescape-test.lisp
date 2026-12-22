(in-package #:css-protocol/tests)


;;; CSS unescape: CSS Syntax 3 §4.3.5 (consume a string token) and §4.3.7
;;; (consume an escaped code point), string context. Contract css-protocol#4:
;;; (css-unescape string) is the reading inverse of the escaping in
;;; values.lisp, so callers that check values (canvas-protocol's
;;; svg-fragment URL rule) can resolve "u\72l(#x)" to "url(#x)" instead of
;;; refusing every backslash.


(deftest unescape-plain-and-literal
  (ok (equal "" (css-unescape "")))
  (ok (equal "red" (css-unescape "red")))
  (ok (equal "100%" (css-unescape "100%")))
  (ok (equal "\"a\"" (css-unescape "\"a\"")))
  ;; backslash + anything that is not a hex digit or a newline is itself
  (ok (equal "a b" (css-unescape "a\\ b")))
  (ok (equal "a\\b" (css-unescape "a\\\\b")))
  (ok (equal "é→" (css-unescape "\\é→"))))


(deftest unescape-hex-digits
  (ok (equal "A" (css-unescape "\\41")))
  (ok (equal "a" (css-unescape "\\61")))
  ;; 1-6 hex digits; leading zeros pad
  (dolist (pad '("" "0" "00" "000" "0000"))
    (ok (equal "A" (css-unescape (format nil "\\~A41" pad)))))
  ;; no more than 6 digits are consumed
  (ok (equal (concatenate 'string (string (code-char #x1F6)) "00")
             (css-unescape "\\0001F600")))
  ;; hex digits are greedy
  (ok (equal (string (code-char #x4AB)) (css-unescape "\\4Ab")))
  (ok (equal "😀" (css-unescape "\\01F600"))))


(deftest unescape-hex-trailing-whitespace
  ;; one optional whitespace terminates the escape and is consumed
  ;; (CRLF counts as one)
  (dolist (ws (list (string #\Space) (string #\Tab) (string #\Newline)
                    (string #\Return) (string #\Page)
                    (format nil "~C~C" #\Return #\Newline)))
    (ok (equal "A" (css-unescape (format nil "\\41~A" ws)))))
  ;; only one whitespace belongs to the escape
  (ok (equal "A " (css-unescape "\\41  ")))
  ;; a non-hex non-whitespace code point ends the escape
  (ok (equal "Ax" (css-unescape "\\41x")))
  ;; the terminator lets real hex digits follow: the spec's "\26 B" is "&B"
  (ok (equal "&B" (css-unescape "\\26 B")))
  (ok (equal (string (code-char #x26B)) (css-unescape "\\26B"))))


(deftest unescape-replacement-character
  ;; zero, surrogates and > #x10FFFF become U+FFFD (§4.3.7)
  (dolist (bad '("\\0" "\\000000" "\\D800" "\\DFFF" "\\110000"))
    (ok (equal (string (code-char #xFFFD)) (css-unescape bad))))
  ;; the maximum code point stays
  (ok (equal (string (code-char #x10FFFF)) (css-unescape "\\10FFFF"))))


(deftest unescape-line-continuation
  ;; string context: backslash + newline (LF, CR, FF, CRLF) disappears
  (dolist (newline (list #\Newline #\Return #\Page))
    (ok (equal "ab" (css-unescape (concatenate 'string "a\\" (string newline) "b")))))
  (ok (equal "ab" (css-unescape (format nil "a\\~C~Cb" #\Return #\Newline)))))


(deftest unescape-invalid-escape
  ;; a lone trailing backslash is a syntax error carrying the input
  (ok (signals (css-unescape "a\\") 'css-invalid-escape))
  (ok (signals (css-unescape "a\\") 'css-syntax-error))
  (let ((c (condition-of (lambda () (css-unescape "a\\"))))
        (restarts nil))
    (ok (equal "a\\" (css-error-input c)))
    (ok (search "escape" (princ-to-string c)))
    (handler-case
        (handler-bind ((css-invalid-escape
                         (lambda (x)
                           (setf restarts (list (find-restart 'use-value x)
                                                (find-restart 'skip-invalid x))))))
          (css-unescape "a\\"))
      (css-invalid-escape () nil))
    (ok (and (first restarts) (second restarts))
        "use-value and skip-invalid")))


(deftest unescape-escape-restarts
  ;; use-value replaces the input and it is unescaped again
  (ok (equal "A"
             (handler-bind ((css-invalid-escape
                              (lambda (c)
                                (invoke-restart (find-restart 'use-value c) "A"))))
               (css-unescape "a\\"))))
  ;; skip-invalid returns NIL
  (ok (null (handler-bind ((css-invalid-escape
                             (lambda (c)
                               (invoke-restart (find-restart 'skip-invalid c)))))
                (css-unescape "a\\")))))


(deftest unescape-roundtrip-ident
  ;; the inverse of the values.lisp escaping for NUL-free strings
  (dolist (s '("a" "a b" "1st" "-x" "--" "_9" "\\x" "a\\b" "é→" "%"))
    (ok (equal s (css-unescape (css-ident s))))))


(deftest unescape-url-function
  ;; the motivating case of css-protocol#4
  (ok (equal "url(#x)" (css-unescape "u\\72l(#x)")))
  (ok (equal "src(image.png)" (css-unescape "src(\\69 mage.png)"))))


(deftest unescape-type-error
  (ok (signals (css-unescape 42) 'type-error)))

