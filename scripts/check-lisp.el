;;; check-lisp.el --- Batch source checks for navbar.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Check Lisp syntax and documentation without loading the files under test.

;;; Code:

(require 'checkdoc)

(defun navbar-check-lisp (files)
  "Check syntax and documentation in FILES, exiting nonzero on findings."
  (let ((warnings 0))
    (dolist (file files)
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name file))
        (insert-file-contents buffer-file-name)
        (emacs-lisp-mode)
        (check-parens)
        (checkdoc-current-buffer t))
      (let ((diagnostics (get-buffer checkdoc-diagnostic-buffer)))
        (when diagnostics
          (with-current-buffer diagnostics
            (goto-char (point-min))
            (while (re-search-forward "^.+[.]el:[[:digit:]]+: .+" nil t)
              (setq warnings (1+ warnings))
              (message "%s" (match-string 0))))
          (kill-buffer diagnostics))))
    (message "Checkdoc: %d warnings in %d files" warnings (length files))
    (when (> warnings 0)
      (kill-emacs 1))))

(provide 'check-lisp)
;;; check-lisp.el ends here
