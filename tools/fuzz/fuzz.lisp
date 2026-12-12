(in-package #:pg-are-fuzz)

(defun covered-points ()
  ;; SBCL's older snapshots store path/covered pairs. Newer snapshots use
  ;; per-file bit vectors. Keep the compatibility check local to this tool.
  (loop for file in (sb-cover:save-coverage)
        sum (if (bit-vector-p (cddr file))
                (count 1 (cddr file))
                (count-if (lambda (path) (eq (cdr path) t)) (cdr file)))))

(defun shrink-case (original kind postgres)
  (let ((case (copy-list original))
        (remaining 256))
    (flet ((try (slot value)
             (when (plusp remaining)
               (decf remaining)
               (let ((candidate (copy-list case)))
                 (setf (nth slot candidate) value)
                 (when (equal kind (compare-case candidate postgres))
                   (setf case candidate)
                   t)))))
      (loop
        for before = (+ (length (first case)) (length (second case)))
        do (dolist (slot '(1 0))
             (loop for width = (length (nth slot case)) then (floor width 2)
                   while (and (plusp width) (plusp remaining))
                   do (loop with start = 0
                            for string = (nth slot case)
                            while (and (<= (+ start width) (length string)) (plusp remaining))
                            unless (try slot (splice string start (+ start width) ""))
                              do (incf start))))
        until (or (zerop remaining) (= before (+ (length (first case)) (length (second case))))))
      (when (third case) (try 2 nil)))
    case))

(defun write-finding (output seed iteration original minimized kind observations)
  (let* ((directory (uiop:ensure-directory-pathname output))
         (name (format nil "failure-~D-~D" seed iteration)))
    (ensure-directories-exist directory)
    (loop for suffix from 0
          for filename = (if (zerop suffix) name (format nil "~A-~D" name suffix))
          for path = (make-pathname :name filename :type "sexp" :defaults directory)
          for stream = (open path :direction :output :if-exists nil :external-format :utf-8)
          when stream
            do (unwind-protect
                    (let ((*print-readably* t))
                      (pprint (list :version 1 :case minimized :original original
                                    :kind kind :seed seed :iteration iteration :observations observations)
                              stream)
                      (terpri stream))
                 (close stream))
               (format t "~&Discrepancy ~S at iteration ~D~%Replay: ~A~%" kind iteration path)
               (return))))

(defun replay-file (path postgres)
  (let* ((data (with-open-file (stream path :external-format :utf-8)
                 (let ((*read-eval* nil))
                   (read stream))))
         (case (getf data :case))
         (wanted (getf data :kind)))
    (unless (and (eql (getf data :version) 1) (bounded-case-p case))
      (error "Not a version-1 fuzz case: ~A." path))
    (when (and (member :postgres wanted) (not postgres))
      (error "Replay of ~A requires --postgres PATH." path))
    (multiple-value-bind (kind observations) (compare-case case postgres)
      (format t "~&~A: ~:[no discrepancy~;~:*~S~]~%" path kind)
      (when kind
        (when (and wanted (not (equal kind wanted)))
          (format t "~&Recorded discrepancy was ~S.~%" wanted))
        (pprint observations)
        (terpri))
      (not (null kind)))))

(defun replay-cases (location postgres)
  (let* ((directory (uiop:directory-exists-p location))
         (files (if directory
                    (sort (directory (merge-pathnames "*.sexp" directory)) #'string< :key #'namestring)
                    (list location))))
    (unless files (error "No .sexp replay cases in ~A." location))
    (if (plusp (count-if (lambda (file) (replay-file file postgres)) files)) 1 0)))

(defun explore (seed iterations seconds output postgres)
  (let* ((*random-state* (sb-ext:seed-random-state seed))
         (seeds (seed-cases))
         (corpus (make-array 0 :adjustable t :fill-pointer 0))
         (retained (make-hash-table :test 'equal))
         (budget (or iterations (and (not seconds) 1000)))
         (deadline (when seconds (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
         (coverage 0)
         (tried 0))
    (sb-cover:reset-coverage)
    (unwind-protect
         (loop while (and (or (not budget) (< tried budget))
                          (or (not deadline) (< (get-internal-real-time) deadline)))
               for case = (next-case seeds corpus)
               do (incf tried)
                  (multiple-value-bind (kind observations) (compare-case case postgres)
                    (let ((points (covered-points)))
                      (when (> points coverage)
                        (unless (gethash case retained)
                          (setf (gethash case retained) t)
                          (vector-push-extend case corpus))
                        (setf coverage points)))
                    (when kind
                      (let* ((smaller (shrink-case case kind postgres))
                             (checked (multiple-value-list (compare-case smaller postgres))))
                        (if (equal (first checked) kind)
                            (write-finding output seed tried case smaller kind (second checked))
                            (write-finding output seed tried case case kind observations)))
                      (return-from explore 1)))
               finally
                  (when (and (plusp tried) (zerop coverage))
                    (error "SB-COVER did not record any coverage for pg-are."))
                  (return 0))
      (format t "~&Seed ~D, tried ~D, ~D initial seeds, ~D cases retained by coverage, ~D covered points~%"
              seed tried (length seeds) (length corpus) coverage))))

(defun run (&key (seed 1) iterations seconds (output "fuzz-findings/") coverage replay postgres)
  (unwind-protect
       (if replay (replay-cases replay postgres) (explore seed iterations seconds output postgres))
    (when coverage
      (format t "~&Coverage report: ~A~%"
              (sb-cover:report (uiop:ensure-directory-pathname coverage))))))
