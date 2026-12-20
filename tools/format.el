;;; format.el --- Batch formatter for pg-are -*- lexical-binding: t; -*-

(require 'package)
(package-initialize)

(unless (require 'slime nil t)
  (error "SLIME is not installed; install the `slime' package from MELPA"))
(require 'slime-cl-indent)
(slime-setup '(slime-cl-indent))

(setq-default indent-tabs-mode nil)
(setq make-backup-files nil
      create-lockfiles nil
      slime-net-coding-system 'utf-8-unix)

(defun pg-are-format-wait-for-connection (timeout)
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (slime-connected-p)) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (unless (slime-connected-p)
      (error "Timed out waiting for the SLIME connection"))))

(defun pg-are-format-wait-for-indentation (timeout)
  (let ((deadline (+ (float-time) timeout))
        (updated nil))
    (let ((hook (lambda (&rest _)
                  (setq updated t))))
      (add-hook 'slime-indentation-update-hooks hook)
      (unwind-protect
          (progn
            (slime-update-indentation)
            (while (and (not updated) (< (float-time) deadline))
              (accept-process-output nil 0.1))
            (unless updated
              (error "Timed out waiting for SLIME indentation information")))
        (remove-hook 'slime-indentation-update-hooks hook)))))

(defun pg-are-format--lisp-command (root program)
  (let ((asd (expand-file-name "pg-are.asd" root)))
    (list program
          "--noinform"
          "--disable-debugger"
          "--eval" "(require :asdf)"
          "--eval" (format "(asdf:load-asd (pathname %s))" (prin1-to-string asd))
          "--eval" "(asdf:load-system \"pg-are\")")))

(defun pg-are-format-files (files check-only)
  (let (changed)
    (dolist (file files)
      (let* ((path (expand-file-name file))
             (buffer (progn
                       (unless (file-regular-p path)
                         (error "format: not a regular file: %s" path))
                       (find-file-noselect path))))
        (with-current-buffer buffer
          (unless (derived-mode-p 'lisp-mode)
            (lisp-mode))
          (let ((original (buffer-substring-no-properties (point-min) (point-max))))
            (indent-region (point-min) (point-max))
            (if (equal original
                       (buffer-substring-no-properties (point-min) (point-max)))
                (message "format: %s is already formatted" path)
              (if check-only
                  (progn
                    (push path changed)
                    (message "format: %s needs formatting" path))
                (save-buffer)
                (message "format: formatted %s" path)))))))
    (when changed
      (message "format: check failed for %s"
               (mapconcat #'identity (nreverse changed) ", "))
      (kill-emacs 1))))

(let* ((root (or (getenv "PG_ARE_ROOT")
                 (error "PG_ARE_ROOT is not set")))
       (program (or (getenv "PG_ARE_LISP_INFERIOR")
                    (error "PG_ARE_LISP_INFERIOR is not set")))
       (check-only (equal (getenv "PG_ARE_FORMAT_CHECK") "1"))
       (files (if (equal (car command-line-args-left) "--")
                  (cdr command-line-args-left)
                command-line-args-left)))
  (unless files
    (error "Pass one or more Lisp source files to format"))
  (setq command-line-args-left nil)
  (setq slime-lisp-implementations
        `((pg-are (,@(pg-are-format--lisp-command root program))
                  :coding-system utf-8-unix))
        slime-default-lisp 'pg-are)
  (slime)
  (pg-are-format-wait-for-connection 60)
  (pg-are-format-wait-for-indentation 60)
  (pg-are-format-files files check-only))

;;; format.el ends here
