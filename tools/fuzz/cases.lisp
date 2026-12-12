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

(defun field-case ()
  ;; The short field scanner accepts records of 32 through 63 bytes.
  (let* ((size (choose #(31 32 33 47 62 63 64)))
         (name (make-string (- size 11) :initial-element #\x))
         (row (format nil "AB:~A:12::N:4" name)))
    (case (random 5)
      (0 (setf (char row (random size)) #\:))
      (1 (setf (char row (- size 3)) #\Z))
      (2 (setf (char row 1) #\:)))
    (list "^([A-F]+):([^:]+):([0-9]*):([^:]*):([YN]):([0-9]+)$" row nil)))

(defun capture-case ()
  ;; Multiple splits can give the same whole match. Vary which splits
  ;; are observable, including when a group participates more than once.
  (let* ((prefix (choose #("a*" "a+?" "[ab]*?" "a{0,2}" "(a*)")))
         (middle (choose #("(ab)?" "(?:ab)*" "(ab)??" "(a|ab)" "(ab)*")))
         (tail (choose #("(.*)" "(b*)" "(.*?)" "((a*)b*)")))
         (body (concatenate 'string prefix middle tail))
         (pattern (format nil (choose #("(~A)" "^(~A)$" "((~A)$)" "(~A)*" "(~A)+$")) body)))
    (list pattern (choose #("ab" "aab" "abab" "aaabb" "baab")) nil)))

(defun boundary-case ()
  (destructuring-bind (pattern hit)
      (choose #(("needle" "needle") ("[a-z][0-9][A-Z]" "a7Z")
                ("id=([0-9]+) " "id=17 ") ("[a-z]{3,8}" "abcde")
                ("alpha|alphabet|beta|gamma" "alphabet")
                ("(?:elog|ereport)\\([A-Z]+," "ereport(ERROR,")))
    (let ((pad (make-string (choose #(15 16 17 31 32 33 63 64 65 127 128 255 256))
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
