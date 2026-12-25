;;; compile-config.el --- Compile the tangled MCG config -*- lexical-binding: t; -*-
;;
;; Two jobs, both of which the config needs before startup can be fast:
;;
;;   1. byte-compile every generated .el so Emacs loads compiled code;
;;   2. optionally native-compile them into the same eln cache that
;;      early-init.el redirects to, so the eln is ready before the first
;;      interactive session.
;;
;; Load path is taken from the config itself (`mcg-init-paths' +
;; `mcg-setup-load-path'), so compilation sees exactly the libraries the
;; runtime sees -- otherwise every lazy-loaded package shows up as a
;; "not known to be defined" warning.
;;
;; Usage:
;;   emacs -Q --batch -l scripts/compile-config.el
;;   emacs -Q --batch -l scripts/compile-config.el --eval "(mcg-compile-config :native t)"
;;
;; Environment:
;;   MCG_COMPILE_VERBOSE=1  dump compiler warnings instead of just counting.

;;; Code:

(defconst mcg-compile--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "Repository emacs/ directory this script lives under.")

(defconst mcg-compile--config-dir (expand-file-name "site-lisp/config" mcg-compile--root))
(defconst mcg-compile--cache-dir (expand-file-name ".cache/eln-cache" mcg-compile--root))

(defconst mcg-compile--warning-report
  (expand-file-name ".cache/compile-warnings.log" mcg-compile--root)
  "File receiving the latest compiler warning report for baseline tracking.")

(defvar mcg-compile--warnings 0
  "Number of compiler warnings seen in the last run.")

(defconst mcg-compile--macro-providers
  '(consult hydra transient)
  "Packages providing macros the config uses in lazy blocks.
A macro that is not defined when a file is compiled is silently
compiled as an ordinary function call, so its arguments get
evaluated: compiling `(consult-customize consult-theme ...)' without
consult loaded produced a `void-variable consult-theme' at runtime,
and `(transient-define-prefix mcg/magit-menu ...)' without transient
produced a `void-variable mcg/magit-menu'.  Loading the providers
first keeps the expansion identical to what an interpreted load would
do, and a missing provider aborts the run instead of shipping .elc
that only fail at load time.")

(defvar mcg-compile--missing-macro-providers nil
  "Macro providers that could not be loaded during setup.")

(defun mcg-compile--setup ()
  "Prepare an environment equivalent to the real startup load path."
  (setq user-emacs-directory mcg-compile--root)
  ;; Core .el files edited since the last build must not be shadowed by
  ;; their older .elc during setup, or macros and helpers come from stale code.
  (setq load-prefer-newer t)
  (add-to-list 'load-path (expand-file-name "site-lisp/config/core" mcg-compile--root))
  (require 'core-lib)
  (mcg-init-paths mcg-compile--root)
  (mcg-setup-load-path)
  ;; Send native output where early-init.el sends it at runtime.
  (when (and (fboundp 'native-comp-available-p) (native-comp-available-p))
    (make-directory mcg-compile--cache-dir t)
    (setq native-comp-eln-load-path
          (cons (file-name-as-directory mcg-compile--cache-dir)
                (remove (file-name-as-directory mcg-compile--cache-dir)
                        native-comp-eln-load-path))))
  ;; Macros must exist before they are compiled, not before they run.
  (setq mcg-compile--missing-macro-providers
        (seq-remove (lambda (feature) (require feature nil t))
                    mcg-compile--macro-providers))
  (dolist (feature mcg-compile--missing-macro-providers)
    (princ (format "  ERROR %s missing; its macros would compile as function calls\n"
                   feature)))
  t)

(defun mcg-compile--config-files ()
  "Return every generated .el file under the config directory."
  (sort (directory-files-recursively mcg-compile--config-dir "\\.el\\'")
        #'string<))

(defun mcg-compile--elc-name (file)
  "Return the .elc path that byte-compiling FILE writes."
  (concat (file-name-sans-extension file) ".elc"))

(defun mcg-compile--count-warnings (from)
  "Count warnings logged after buffer position FROM in the compile log."
  (let ((log (get-buffer "*Compile-Log*")))
    (if (not (buffer-live-p log))
        0
      (with-current-buffer log
        (save-excursion
          (goto-char from)
          (how-many "Warning:" (point) (point-max)))))))

(defconst mcg-compile--optional-config-files
  '(("init-etaf-keys.el" . etaf)
    ("init-etaf-modules.el" . etaf))
  "Generated config files that require an optional third-party package.
When the package is not installed, compiling the file cannot succeed and
must not fail the whole build; it is reported as skipped instead.")

(defun mcg-compile--optional-missing (file)
  "Return the missing optional package for FILE, or nil."
  (let ((entry (cl-find-if (lambda (item)
                             (string-suffix-p (car item) file))
                           mcg-compile--optional-config-files)))
    (and entry (not (locate-library (symbol-name (cdr entry))))
         (symbol-name (cdr entry)))))

(defconst mcg-compile--stamp
  (or load-file-name buffer-file-name)
  "This script; a .elc older than it may have been built by older rules.")

(defun mcg-compile--elc-outdated-p (file)
  "Return non-nil when FILE needs (re)compilation.
An .elc older than this script is rebuilt: the rules that decide which
macros get preloaded live here, so an .elc compiled before the current
rules can have expanded a macro call into a plain function call and stay
silently broken for as long as its mtime looks current."
  (let ((elc (mcg-compile--elc-name file)))
    (or (not (file-exists-p elc))
        (file-newer-than-file-p file elc)
        (and mcg-compile--stamp
             (file-newer-than-file-p mcg-compile--stamp elc)))))

(defun mcg-compile--compile-file (file &optional force)
  "Byte-compile FILE, returning non-nil on success.
With FORCE, recompile even when the .elc is current."
  (let ((log-before 0))
    (when (get-buffer "*Compile-Log*")
      (with-current-buffer "*Compile-Log*" (setq log-before (point-max))))
    (condition-case err
        (let ((ok (byte-compile-file file)))
          (setq mcg-compile--warnings
                (+ mcg-compile--warnings
                   (mcg-compile--count-warnings log-before)))
          (and ok t))
      (error
       (princ (format "  ERROR %s: %s\n" file (error-message-string err)))
       nil))))

(defun mcg-compile--native-compile-file (file)
  "Native-compile FILE, returning non-nil on success."
  (condition-case err
      (progn (native-compile file) t)
    (error
     (princ (format "  NATIVE ERROR %s: %s\n" file (error-message-string err)))
     nil)))

(defun mcg-compile-config (&rest args)
  "Compile the generated config.
ARGS is a plist: `:native' also native-compiles, `:force' recompiles
even when outputs are current.  Returns the number of failures and
kills Emacs with a non-zero status when anything failed."
  (let* ((native (plist-get args :native))
         (force (plist-get args :force))
         (verbose (getenv "MCG_COMPILE_VERBOSE"))
         (files (mcg-compile--config-files))
         (compiled 0)
         (skipped 0)
         (optional 0)
         (failed 0))
    (mcg-compile--setup)
    (when mcg-compile--missing-macro-providers
      (princ "Aborting: .elc compiled without those macros fails at load time.\n")
      (kill-emacs 1))
    (princ (format "Compiling %d config files (native: %s)\n"
                   (length files) (if native "yes" "no")))
    (let ((inhibit-message (not verbose)))
      (dolist (file files)
        (cond
         ((and (not force) (not (mcg-compile--elc-outdated-p file)))
          (setq skipped (1+ skipped)))
         ((mcg-compile--optional-missing file)
          (setq optional (1+ optional))
          (princ (format "  SKIP %s (optional package %s not installed)\n"
                         (file-relative-name file mcg-compile--root)
                         (mcg-compile--optional-missing file))))
         ((mcg-compile--compile-file file force)
          (setq compiled (1+ compiled)))
         (t
          (setq failed (1+ failed))))))
    (princ (format "byte-compile: %d compiled, %d up to date, %d skipped (optional), %d failed, %d warnings\n"
                   compiled skipped optional failed mcg-compile--warnings))
    (when (> compiled 0)
      (make-directory (file-name-directory mcg-compile--warning-report) t)
      (with-temp-file mcg-compile--warning-report
        (insert (format "Compiled %d files; warnings: %d\n\n"
                        compiled mcg-compile--warnings))
        ;; A clean build may not leave a *Compile-Log* buffer at all; write
        ;; the report anyway so an older warning report cannot stay behind.
        (when (buffer-live-p (get-buffer "*Compile-Log*"))
          (insert-buffer-substring (get-buffer "*Compile-Log*")))))
    (when (and native (not (and (fboundp 'native-comp-available-p)
                                (native-comp-available-p))))
      (princ "native-compile: unavailable in this Emacs build, skipped\n"))
    (when (and native (fboundp 'native-comp-available-p) (native-comp-available-p))
      (let ((ok 0) (nfail 0))
        (dolist (file files)
          (unless (mcg-compile--optional-missing file)
            (if (mcg-compile--native-compile-file file)
                (setq ok (1+ ok))
              (setq nfail (1+ nfail)))))
        (setq failed (+ failed nfail))
        (princ (format "native-compile: %d ok, %d failed -> %s\n"
                       ok nfail mcg-compile--cache-dir))))
    (kill-emacs (if (> failed 0) 1 0))))

(provide 'compile-config)
;;; compile-config.el ends here
