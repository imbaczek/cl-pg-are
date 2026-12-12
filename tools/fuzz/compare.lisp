(in-package #:pg-are-fuzz)

(defun observe (run)
  (handler-case (list :ok (funcall run))
    (pg-are:invalid-pattern (condition)
      (list :invalid (pg-are:invalid-pattern-diagnostic condition)))
    (pg-are:unsupported-pattern () (list :unsupported))
    (error (condition)
      (list :exception (type-of condition) (princ-to-string condition)))))

(defun with-observation (object run)
  (if (eq (first object) :ok)
      (observe (lambda () (funcall run (second object))))
      object))

(defun span (start end limit &optional (offset 0))
  (when (or start end)
    (assert (and (integerp start) (integerp end) (<= offset start end limit)))
    (list (- start offset) (- end offset))))

(defun scan-spans (scanner text start end)
  (multiple-value-bind (begin finish starts ends)
      (pg-are:scan scanner text :start start :end end)
    (if (or begin finish)
        (progn
          (assert (and (vectorp starts) (vectorp ends) (= (length starts) (length ends))))
          (cons (span begin finish end start)
                (map 'list (lambda (lo hi) (span lo hi end start)) starts ends)))
        (assert (not (or starts ends))))))

(defun scan-into-spans (scanner text start end)
  (let ((starts (make-array (1+ +max-captures+) :initial-element :unchanged))
        (ends (make-array (1+ +max-captures+) :initial-element :unchanged)))
    (multiple-value-bind (begin finish count)
        (pg-are:scan-into scanner text starts ends :start start :end end)
      (let ((used (if begin count 0)))
        (assert (and (integerp used) (<= 0 used +max-captures+)))
        (assert (loop for index from used below (length starts)
                      always (and (eq (svref starts index) :unchanged)
                                  (eq (svref ends index) :unchanged))))
        (if (or begin finish)
            (cons (span begin finish end start)
                  (loop for index below count
                        collect (span (svref starts index) (svref ends index) end start)))
            (assert (null count)))))))

(defun scan-strings (scanner text start end shared)
  (multiple-value-bind (whole captures)
      (pg-are:scan-to-strings scanner text :start start :end end :sharedp shared)
    (if whole
        (progn
          (assert (and (stringp whole) (vectorp captures)))
          (cons whole (coerce captures 'list)))
        (assert (null captures)))))

(defun observe-lisp (pattern text fold)
  (let* ((boolean (observe (lambda () (pg-are:compile-pattern pattern :ignore-case fold :capture nil))))
         (capturing (observe (lambda () (pg-are:compile-pattern pattern :ignore-case fold))))
         (scanner (observe (lambda () (pg-are:create-scanner pattern :case-insensitive-mode fold
                                                            :single-line-mode t))))
         (into (observe (lambda () (pg-are:create-scanner-into pattern :case-insensitive-mode fold
                                                              :single-line-mode t))))
         (length (length text))
         (backing (concatenate 'string "x" text "y"))
         (slice (make-array (+ length 2) :element-type (array-element-type backing)
                           :displaced-to backing)))
    (flet ((boolean-result (compiled &optional (subject text) workspace poll)
             (not (null (pg-are:match-p compiled subject :workspace workspace :poll poll))))
           (first-span (compiled &optional (subject text) workspace poll)
             (multiple-value-bind (start end) (pg-are:match-span compiled subject :workspace workspace :poll poll)
               (span start end length))))
      (append
       ;; Identical ASCII text can use different literal, DFA and SIMD paths.
       ;; Exercise both representations with the same compiled programs.
       (when (every (lambda (c) (typep c 'base-char)) text)
         (let ((base (coerce text 'simple-base-string))
               (padded (coerce backing 'simple-base-string)))
           (list (cons :base-match-p
                       (with-observation boolean (lambda (c) (boolean-result c base))))
                 (cons :base-match-span
                       (with-observation capturing (lambda (c) (first-span c base))))
                 (cons :base-scan
                       (with-observation scanner (lambda (c) (scan-spans c padded 1 (1+ length)))))
                 (cons :base-scan-into
                       (with-observation into (lambda (c) (scan-into-spans c base 0 length)))))))
       (list
        (cons :match-p (with-observation boolean #'boolean-result))
        (cons :match-p-workspace
              (with-observation boolean (lambda (compiled)
                                          (boolean-result compiled text (pg-are:make-workspace compiled length) #'values))))
        (cons :match-p-capturing (with-observation capturing #'boolean-result))
        (cons :match-span (with-observation capturing #'first-span))
        (cons :match-span-workspace
              (with-observation capturing (lambda (compiled)
                                            (first-span compiled text (pg-are:make-workspace compiled length) #'values))))
        (cons :scan (with-observation scanner (lambda (compiled) (scan-spans compiled text 0 length))))
        (cons :scan-into (with-observation into (lambda (compiled) (scan-into-spans compiled text 0 length))))
        (cons :bounded-scan
              (with-observation scanner (lambda (compiled) (scan-spans compiled backing 1 (1+ length)))))
        (cons :bounded-scan-into
              (with-observation into (lambda (compiled) (scan-into-spans compiled slice 1 (1+ length)))))
        (cons :displaced-scan
              (with-observation scanner (lambda (compiled) (scan-spans compiled slice 1 (1+ length)))))
        (cons :scan-to-strings
              (with-observation scanner (lambda (compiled) (scan-strings compiled text 0 length nil))))
        (cons :shared-scan-to-strings
              (with-observation scanner (lambda (compiled) (scan-strings compiled slice 1 (1+ length) t)))))))))

(sb-alien:define-alien-routine ("pg_are_reference" reference-match) sb-alien:int
  (pattern sb-alien:system-area-pointer) (pattern-length sb-alien:size-t)
  (text sb-alien:system-area-pointer) (text-length sb-alien:size-t)
  (ignore-case sb-alien:int) (spans sb-alien:system-area-pointer)
  (capacity sb-alien:size-t) (diagnostic sb-alien:system-area-pointer)
  (diagnostic-length sb-alien:size-t))

(defun utf32-buffer (string)
  (let ((codes (make-array (max 1 (length string)) :element-type '(unsigned-byte 32))))
    (map-into codes #'char-code string)
    codes))

(defun observe-reference (pattern text fold)
  (let* ((pattern-codes (utf32-buffer pattern))
         (text-codes (utf32-buffer text))
         (capacity (1+ +max-captures+))
         (spans (make-array (* 2 capacity) :element-type '(signed-byte 64)))
         (diagnostic (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
         (result (sb-sys:with-pinned-objects (pattern-codes text-codes spans diagnostic)
                   (reference-match (sb-sys:vector-sap pattern-codes) (length pattern)
                                    (sb-sys:vector-sap text-codes) (length text)
                                    (if fold 1 0) (sb-sys:vector-sap spans) capacity
                                    (sb-sys:vector-sap diagnostic) (length diagnostic)))))
    (cond ((= result -1)
           (list :invalid (sb-ext:octets-to-string diagnostic :end (position 0 diagnostic))))
          ((= result -2) (list :unsupported))
          ((<= 0 result capacity)
           (list :ok (loop for index below (* 2 result) by 2
                           for start = (aref spans index)
                           for end = (aref spans (1+ index))
                           collect (if (= start end -1) nil (span start end (length text))))))
          (t (list :exception :reference-status result)))))

(defun first-capture-span (spans)
  (if (rest spans) (second spans) (first spans)))

(defun find-difference (observations text)
  (block difference
    (dolist (entry observations)
      (when (eq (second entry) :exception)
        (return-from difference (list :exception (first entry) (third entry)))))
    (flet ((span-strings (spans)
             (mapcar (lambda (pair) (when pair (apply #'subseq text pair))) spans)))
      (labels ((check (left right &key (project-left #'identity) (project-right #'identity) same-support)
                 (let ((a (cdr (assoc left observations)))
                       (b (cdr (assoc right observations))))
                   (when (and a b
                              (or same-support
                                  (and (not (eq (first a) :unsupported))
                                       (not (eq (first b) :unsupported))))
                              (not (if (and (eq (first a) :ok) (eq (first b) :ok))
                                       (equal (funcall project-left (second a))
                                              (funcall project-right (second b)))
                                       (equal a b))))
                     (return-from difference (list :difference left right (first a) (first b)))))))
        (check :match-p :base-match-p :same-support t)
        (check :match-span :base-match-span :same-support t)
        (check :scan :base-scan :same-support t)
        (check :scan :base-scan-into :same-support t)
        (check :match-p :match-p-workspace :same-support t)
        (check :match-p :match-p-capturing)
        (check :match-span :match-span-workspace :same-support t)
        (check :scan :scan-into :same-support t)
        (check :scan :bounded-scan :same-support t)
        (check :scan :bounded-scan-into :same-support t)
        (check :scan :displaced-scan :same-support t)
        (check :scan :scan-to-strings :project-left #'span-strings :same-support t)
        (check :scan :shared-scan-to-strings :project-left #'span-strings :same-support t)
        (check :match-p :scan :project-right (lambda (spans) (not (null spans))))
        (check :match-span :scan :project-right #'first-capture-span)
        (check :scan :postgres)
        (check :match-p :postgres :project-right (lambda (spans) (not (null spans))))
        (check :match-span :postgres :project-right #'first-capture-span)))
    nil))

(defun compare-case (case postgres)
  (destructuring-bind (pattern text fold) case
    (let ((observations (observe-lisp pattern (coerce text '(simple-array character (*))) fold)))
      (when postgres
        (setf observations (append observations (list (cons :postgres (observe-reference pattern text fold))))))
      (values (find-difference observations text) observations))))
