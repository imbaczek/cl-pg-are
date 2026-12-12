(defpackage #:pg-are-fuzz
  (:use #:cl))

(in-package #:pg-are-fuzz)

(defconstant +max-pattern+ 384)
(defconstant +max-subject+ 384)
(defconstant +max-captures+ (floor +max-pattern+ 2))

(defun bounded-case-p (case)
  (and (consp case) (consp (cdr case)) (consp (cddr case)) (null (cdddr case))
       (stringp (first case)) (<= (length (first case)) +max-pattern+)
       (stringp (second case)) (<= (length (second case)) +max-subject+)
       (member (third case) '(nil t))))

(defun decode-seed-string (value)
  (if (stringp value) value
      (format nil "~{~A~}" (mapcar (lambda (item) (if (integerp item) (code-char item) item))
                                  (rest value)))))

(defun seed-cases ()
  (coerce
   (remove-duplicates
    (append '(("(a*(?:ab)?).*" "ab" nil)
              ("^(a*?(ab)??)b*$" "ab" nil)
              ("a*(ab)?(.*)" "ab" nil)
              ("^([A-F]+):([^:]+):([0-9]*):([^:]*):([YN]):([0-9]+)$" "AB:name:12::N:4" nil)
              ("(?<=x)(a+)\\1" "xaaaa" nil)
              ("(aa|a)(a?)" "aa" nil)
              ("(a)?b" "b" nil)
              ("^(?:x(a+)|y(b+))$" "ybb" nil)
              ("\\y[[:alnum:]_]+\\y" "λfoo漢" nil)
              ("(?:alpha)|(?:alphabet)|beta" "xxalphabet!" nil)
              ("^(a)?(b+)c$" "BBC" t))
            (loop for (nil pattern text fold) in pg-are-tests::*postgres-cases*
                  for case = (list (decode-seed-string pattern) (decode-seed-string text) fold)
                  when (bounded-case-p case) collect case))
    :test #'equal)
   'vector))

(defun choose (choices)
  (elt choices (random (length choices))))

(defun generate-node (depth)
  ;; Return the pattern and a candidate witness. Assertions can constrain
  ;; surrounding generated nodes, so the witness need not be a match.
  (case (if (zerop depth) 0 (random 9))
    ((0 1 2)
     (let ((pair (choose #(("a" "a") ("b" "b") ("λ" "λ") ("é" "é") ("z" "z")
                           ("\\." ".") ("." "x") ("[ab]" "a") ("[^a]" "b")
                           ("[[:digit:]]" "7") ("\\w" "x") ("\\s" " ")
                           ("\\d" "1") ("\\y" "") ("\\m" "")))))
       (values (first pair) (second pair))))
    ((3 4)
     (multiple-value-bind (left left-text) (generate-node (1- depth))
       (multiple-value-bind (right right-text) (generate-node (1- depth))
         (if (< (random 3) 2)
             (values (concatenate 'string left right) (concatenate 'string left-text right-text))
             (values (format nil "(?:~A|~A)" left right) (choose (list left-text right-text)))))))
    ((5 6)
     (multiple-value-bind (body text) (generate-node (1- depth))
       (if (zerop (random 3))
           (values (format nil "(~A)" body) text)
           (destructuring-bind (quantifier min max)
               (choose #(("?" 0 1) ("??" 0 1) ("*" 0 3) ("*?" 0 3)
                         ("+" 1 3) ("+?" 1 3) ("{1,3}" 1 3) ("{2}" 2 2)))
             (values (format nil "(?:~A)~A" body quantifier)
                     (format nil "~{~A~}" (make-list (+ min (random (1+ (- max min))))
                                                   :initial-element text)))))))
    (7
     (let ((pair (choose #(("(?=a)a" "a") ("a(?<=a)" "a") ("(?!a)b" "b")
                           ("b(?<!a)" "b") ("(ab)\\1" "abab") ("(a?)\\1" "aa")))))
       (values (first pair) (second pair))))
    (8 (values "" ""))))

(defun random-subject (length)
  (coerce (loop repeat length collect (choose #(#\a #\b #\A #\B #\0 #\1 #\2
                                                #\Space #\Newline #\: #\! #\λ #\é)))
          'string))

(defun generate-case ()
  (multiple-value-bind (pattern witness) (generate-node (+ 1 (random 3)))
    (let ((mode (choose #("" "" "" "(?m)" "(?p)" "(?w)"))))
      (list (ecase (random 5)
              ((0 1 2) (concatenate 'string mode pattern))
              (3 (concatenate 'string mode "^" pattern "$"))
              (4 (concatenate 'string mode "(" pattern ").*")))
            (ecase (random 6)
              ((0 1 2) witness)
              (3 (concatenate 'string (random-subject (random 5)) witness
                              (random-subject (random 5))))
              (4 (random-subject (random 25)))
              (5 (concatenate 'string (make-string (choose #(31 32 63 64 127 128)) :initial-element #\x)
                              witness)))
            (zerop (random 4))))))

(defun splice (string start end replacement)
  (concatenate 'string (subseq string 0 start) replacement (subseq string end)))

(defun mutate-string (string replacement)
  (let* ((start (random (1+ (length string))))
         (end (+ start (random (1+ (min 8 (- (length string) start)))))))
    (splice string start end replacement)))

(defun mutate-case (case)
  (destructuring-bind (pattern text fold) case
    (ecase (random 8)
      ((0 1) (list pattern
                   (mutate-string text (choose (list "" "a" "ab" "λ" (random-subject (random 12)))))
                   fold))
      ((2 3) (list (mutate-string pattern (choose #("" "a" "?" "()" "[ab]" "|"
                                                   "(?:a)" "{0,2}" "\\y" "\\1")))
                   text fold))
      (4 (list (format nil "^(~A)$" pattern) text fold))
      (5 (list (format nil "(~A).*" pattern) text fold))
      (6 (list pattern (concatenate 'string text text) fold))
      (7 (list pattern text (not fold))))))

(defparameter *field-pattern* "^([A-F]+):([^:]+):([0-9]*):([^:]*):([YN]):([0-9]+)$")

(defun short-field-cases ()
  ;; Keep malformed records inside the short scanner's length window.
  ;; Change one constraint at a time so earlier checks cannot mask later ones.
  (append
   (loop for size in '(32 33 47 62 63)
         append (loop for (first tail) in
                      '(("AB" ":12::N:4") ("AB" ":::Y:4") ("AB" ":12:notes:N:4")
                        ("AB" ":12:N:4") ("AB" ":12:::N:4") ("" ":12::N:4")
                        ("AB" ":12:::4") ("AB" ":12::NN:4") ("AB" ":12::N:")
                        ("AZ" ":12::N:4") ("AB" ":1x::N:4") ("AB" ":12::N:4x"))
                      for width = (- size (length first) 1 (length tail))
                      collect (list *field-pattern*
                                    (concatenate 'string first ":" (make-string width :initial-element #\x) tail)
                                    nil)))
   ;; Exercise the top field bit and the endpoint at byte 63 together.
   (loop with pattern = (format nil "^~{~A:~}([AB])$" (make-list 31 :initial-element "([^:]*)"))
         for last in '("B" "C" "AB" "")
         collect (list pattern
                       (concatenate 'string (make-string (- 32 (length last)) :initial-element #\q)
                                    (make-string 31 :initial-element #\:) last)
                       nil))))

(defun field-case ()
  ;; The short field scanner accepts records of 32 through 63 bytes.
  (let* ((size (choose #(31 32 33 47 62 63 64)))
         (name (make-string (- size 11) :initial-element #\x))
         (row (format nil "AB:~A:12::N:4" name)))
    (case (random 5)
      (0 (setf (char row (random size)) #\:))
      (1 (setf (char row (- size 3)) #\Z))
      (2 (setf (char row 1) #\:)))
    (list *field-pattern* row nil)))

(defun capture-case ()
  ;; Multiple splits can give the same whole match. Vary which splits
  ;; are observable, including when a group participates more than once.
  (let* ((prefix (choose #("a*" "a+?" "[ab]*?" "a{0,2}" "(a*)")))
         (middle (choose #("(ab)?" "(?:ab)*" "(ab)??" "(a|ab)" "(ab)*")))
         (tail (choose #("(.*)" "(b*)" "(.*?)" "((a*)b*)")))
         (body (concatenate 'string prefix middle tail))
         (pattern (format nil (choose #("(~A)" "^(~A)$" "((~A)$)" "(~A)*" "(~A)+$")) body)))
    (list pattern (choose #("ab" "aab" "abab" "aaabb" "baab")) nil)))

(defparameter *probe-examples*
  ;; Keep enough distinct leading bytes to exercise the start-set probes.
  '(("needle" "needle") ("[a-z][0-9][A-Z]" "a7Z")
    ("id=([0-9]+) " "id=17 ") ("[a-z]{3,8}" "abcde")
    ("alpha|alphabet|beta|gamma" "alphabet")
    ("(?:elog|ereport)\\([A-Z]+," "ereport(ERROR,")
    ("[acegikmo]+[0-9]" "a1") ("(?:a|c|e|g|i|k|m|o)[0-9]+" "a1")
    ("[acegikmo]+!" "a!") ("[aeiou][0-9]+" "a1")
    ("av|by|cu|di|ef|fg|gr|ht" "av") ("a|b|c|d|e|f|g|h" "h")
    ("abc|defghijk" "abc") ("agggtaaa|tttaccct" "tttaccct")
    ("Sherlock|Holmes|Watson|Irene|Adler" "Watson")
    ("[a-z]xyz+" "axyz") ("[a-z]+ing" "running")
    ("[a-q][^u-z]{13}x" "a1234567890123x")
    ("[0-9]{1,3}:[0-9]{1,3}" "1:22") ("[0-9]+![A-Z]+" "1!A")
    ("[0-9]{1,3}\\.[0-9]{1,3}\\.[0-9]{1,3}\\.[0-9]{1,3}" "1.2.3.4")
    ("[a-z]+@[a-z]+" "a@b")
    ("αλ|βμ|γν|δξ" "βμ") ("αλπ|βμρ|γνσ|δξτ" "δξτ")
    ("[a-z]{13,}" "abcdefghijklmnop") ("[a-z]{6}" "abcdef")
    ("id=([0-9]+);" "id=17;") ("ab[0-9]+!!" "ab7!!")
    ("bat|dog|foo|zip|log|rag" "rag") ("λπ" "λπ")
    ("ab" "ab") ("a1" "a1") ("1a" "1a") ("12" "12")))

(defun probe-cases ()
  ;; Long misses enter the skipping loops. Place hits both in a full word
  ;; and in the scalar tail, including the shorter arm of unequal alternatives.
  (let ((pad (make-string 320 :initial-element #\_)))
    (append
     (short-field-cases)
     (loop for pattern in '("^([a-z]{6})" "^[a-z]{6}")
           append (loop for prefix in '("abcdef" "abcde1")
                        collect (list pattern (concatenate 'string prefix pad) nil)))
     ;; False delimiters defeat the first-byte shortcut. Vary the hit
     ;; across lanes, partial blocks and the tail of the search window.
     (loop for offset in '(7 15 23 31 32 63 79 95 126 191 287)
           append (loop for (pattern prefix hit) in
                        '(("[0-9]+![A-Z]+" "_!" "1!A")
                          ("id=([0-9]+);;" "id?" "id=123;;")
                          ("a([0-9]+)!!" "a!" "a7!!")
                          ("[a-z]{13,}" "abc_" "abcdefghijklmnop")
                          ("[a-z]{33,}" "abc_" "abcdefghijklmnopqrstuvwxyzabcdefgh"))
                        collect (list pattern
                                      (concatenate 'string prefix (subseq pad (length prefix) offset)
                                                   hit (subseq pad 0 48))
                                      nil)))
     (loop for (pattern hit) in *probe-examples*
           for middle = (concatenate 'string (subseq pad 0 263) hit (subseq pad 263))
           append (list (list pattern pad nil)
                        (list pattern (concatenate 'string pad hit) nil)
                        (list pattern middle nil)
                        (list pattern (string-upcase middle) t))))))

(defun boundary-case ()
  (destructuring-bind (pattern hit) (choose *probe-examples*)
    (let ((pad (make-string (choose #(7 8 9 15 16 17 31 32 33 63 64 65 127 128 255 256))
                            :initial-element #\!)))
      (list pattern (concatenate 'string pad (if (zerop (random 3)) "" hit)) (zerop (random 4))))))

(defun next-case (seeds corpus)
  (let ((case (case (random 16)
                ((0 1 2) (generate-case))
                ((3 4) (choose seeds))
                (5 (field-case))
                (6 (boundary-case))
                (7 (capture-case))
                (otherwise
                 (let ((source (if (and (plusp (length corpus)) (plusp (random 4))) corpus seeds)))
                   (mutate-case (choose source)))))))
    (if (bounded-case-p case) case (generate-case))))
