;;; ob-zig.el --- Org Babel support for Zig -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 MCG
;; Author: mcge <mcgeq@outlook.com>
;; Keywords: org, babel, zig

;;; Commentary:
;; Minimal Org Babel language shim for Zig.  Org's
;; `org-babel-do-load-languages' requires an `ob-zig' feature whenever the
;; `zig' language entry is present, so the executor lives here instead of only
;; inside the configuration module.

;;; Code:

(require 'org)
(require 'ob-core)
(require 'subr-x)

(defvar org-babel-default-header-args:zig '()
  "Default arguments for Zig code blocks.")

(defun ob-zig--call (program args)
  "Run PROGRAM with argument list ARGS.
Return a cons cell (EXIT-CODE . OUTPUT)."
  (with-temp-buffer
    (let ((exit-code (apply #'call-process program nil t nil args)))
      (cons exit-code (buffer-string)))))

(defun org-babel-execute:zig (body params)
  "Execute Zig code block.
BODY is the code content, PARAMS are the parameters."
  (let* ((zig (or (executable-find "zig")
                  (error "Zig compiler not found")))
         (tmp-src-file (org-babel-temp-file "zig-src-" ".zig"))
         (tmp-bin-file (org-babel-temp-file "zig-bin-"))
         (cmdline (cdr (assq :cmdline params)))
         (flags (cdr (assq :flags params)))
         (full-body (org-babel-expand-body:generic body params)))
    (unwind-protect
        (progn
          (with-temp-file tmp-src-file
            (insert full-body))
          (let* ((compile-args
                  (append '("build-exe")
                          (split-string (or flags "") "[[:space:]]+" t)
                          (list (org-babel-process-file-name tmp-src-file)
                                (format "-femit-bin=%s"
                                        (org-babel-process-file-name tmp-bin-file)))))
                 (compile-result (ob-zig--call zig compile-args)))
            (if (not (eql 0 (car compile-result)))
                (concat "Compilation failed:\n" (cdr compile-result))
              (let* ((run-args (split-string (or cmdline "") "[[:space:]]+" t))
                     (run-result (ob-zig--call
                                  (org-babel-process-file-name tmp-bin-file)
                                  run-args)))
                (if (eql 0 (car run-result))
                    (cdr run-result)
                  (format "Execution failed (exit %s):\n%s"
                          (car run-result) (cdr run-result)))))))
      (dolist (file (list tmp-src-file tmp-bin-file
                          (concat tmp-bin-file ".exe")))
        (when (file-exists-p file)
          (ignore-errors (delete-file file)))))))

(provide 'ob-zig)
;;; ob-zig.el ends here