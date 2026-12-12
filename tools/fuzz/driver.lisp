(require :asdf)
(require :sb-cover)

(defun fuzz-usage ()
  (format t "Usage: tools/fuzz.sh [--seed N] [--iterations N] [--seconds N]~%~
             ~20T[--postgres PATH] [--output DIR] [--coverage DIR | --coverage-report]~%~
             ~20T[--replay FILE-OR-DIR]~%~
             Default seed: 1. Default budget: 1000 iterations if no time budget is supplied.~%~
             Findings directory: fuzz-findings/ relative to the caller's working directory.~%"))

(defun fuzz-integer (option argument minimum)
  (let ((number (parse-integer argument :junk-allowed t)))
    (unless (and number (every #'digit-char-p argument) (>= number minimum))
      (error "~A requires an integer >= ~D." option minimum))
    number))

(defun fuzz-options (arguments)
  (loop while arguments
        for option = (pop arguments)
        append (cond
                 ((string= option "--coverage-report") (list :coverage "fuzz-coverage/"))
                 (t
                  (let ((argument (or (pop arguments) (error "~A requires a value." option))))
                    (cond ((string= option "--seed")
                           (list :seed (fuzz-integer option argument 0)))
                          ((string= option "--iterations")
                           (list :iterations (fuzz-integer option argument 0)))
                          ((string= option "--seconds")
                           (list :seconds (fuzz-integer option argument 1)))
                          ((string= option "--postgres") (list :postgres argument))
                          ((string= option "--output") (list :output argument))
                          ((string= option "--coverage") (list :coverage argument))
                          ((string= option "--replay") (list :replay argument))
                          (t (error "Unknown option ~A." option))))))))

(defun fuzz-main (root scratch arguments)
  (when (member arguments '(("--help") ("-h")) :test #'equal)
    (fuzz-usage)
    (return-from fuzz-main 0))
  (let* ((options (fuzz-options arguments))
         (postgres (getf options :postgres))
         (instrument (or (not (getf options :replay)) (getf options :coverage)))
         (directory (merge-pathnames "tools/fuzz/" root)))
    (asdf:initialize-output-translations
     `(:output-translations (t ,scratch) :ignore-inherited-configuration))
    (asdf:load-asd (merge-pathnames "pg-are.asd" root))
    (declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
    (when instrument (proclaim '(optimize (sb-cover:store-coverage-data 3))))
    (asdf:load-system "pg-are" :verbose nil)
    (proclaim '(optimize (sb-cover:store-coverage-data 0)))
    (make-package "PG-ARE-TESTS" :use '("COMMON-LISP"))
    (load (merge-pathnames "postgres-cases.lisp" root))
    (dolist (name '("cases.lisp" "compare.lisp" "fuzz.lisp"))
      (load (merge-pathnames name directory)))
    (when postgres
      (let ((library (merge-pathnames "reference.so" scratch)))
        (uiop:run-program (list (namestring (merge-pathnames "build-reference.sh" directory))
                                postgres (namestring library))
                          :output :interactive :error-output :interactive)
        (sb-alien:load-shared-object library)))
    (apply (fdefinition (find-symbol "RUN" :pg-are-fuzz)) options)))

(destructuring-bind (root scratch &rest arguments) (uiop:command-line-arguments)
  (handler-case (uiop:quit (fuzz-main (pathname root) (pathname scratch) arguments))
    (error (condition)
      (format *error-output* "~&pg-are fuzz: ~A~%" condition)
      (uiop:quit 2))))
