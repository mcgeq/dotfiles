;;; compile-ext.el --- Byte-compile extensions into .cache/ext-elc -*- lexical-binding: t; -*-
;;
;; Extensions are git submodules; writing .elc next to the sources dirties
;; every submodule and gets wiped on the next submodule update.  Instead the
;; outputs mirror the extensions tree under `.cache/ext-elc/<relative>.elc'
;; and `mcg-setup-load-path' puts those cache dirs ahead of the source dirs.
;;
;; Compilation uses the same load-path as runtime, minus the cache entries,
;; so every file is compiled against the current sources and dependency
;; macros resolve the same way they do when the config loads.
;;
;; Usage:
;;   emacs -Q --batch -l scripts/compile-ext.el
;;   emacs -Q --batch -l scripts/compile-ext.el --eval "(mcg-compile-extensions :force t)"
;;
;; Environment:
;;   MCG_COMPILE_EXT_VERBOSE=1  show compiler messages.

;;; Code:

(defconst mcg-compile-ext--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "Repository emacs/ directory this script lives under.")

(defconst mcg-compile-ext--stamp
  (or load-file-name buffer-file-name)
  "This script; a cached .elc older than it is rebuilt.")

(defvar mcg-compile-ext--warnings 0
  "Number of compiler warnings seen in the last run.")

(defconst mcg-compile-ext--optional-dependency-pattern
  (concat "Cannot open load file.*\\(avy\\|dash\\|deferred\\)\\|"
          "Symbol's value as variable is void: zmq-")
  "Errors caused by optional third-party packages that are not bundled.
Such failures are reported as SKIP, not as compile failures.")

(defun mcg-compile-ext--optional-failure-p (message)
  "Return non-nil when MESSAGE is a missing optional dependency."
  (and (stringp message)
       (string-match-p mcg-compile-ext--optional-dependency-pattern message)))

(defun mcg-compile-ext--setup ()
  "Prepare the runtime load-path, then drop cached .elc entries from it.
Compiling against previously cached .elc would hide stale macro
definitions in the very files being rebuilt."
  (setq user-emacs-directory mcg-compile-ext--root
        ;; Generated .el may be newer than a stale .elc from an older build.
        load-prefer-newer t)
  ;; Load bytecomp before binding its special variables; otherwise the let
  ;; below is lexical and loading bytecomp errors on the defvar.
  (require 'bytecomp)
  (add-to-list 'load-path
               (expand-file-name "site-lisp/config/core" mcg-compile-ext--root))
  (require 'core-lib)
  (mcg-init-paths mcg-compile-ext--root)
  (mcg-setup-load-path)
  ;; lsp-bridge adds its acm/ subdirectory to load-path at runtime; compile
  ;; must see the same path or every acm file fails on missing macros/vars.
  ;; `locate-library' may resolve to the cached .elc mirror, so use the
  ;; source tree explicitly.
  (let ((acm (expand-file-name "lsp/lsp-bridge/acm/" mcg-extensions-dir)))
    (when (file-directory-p acm)
      (add-to-list 'load-path (file-name-as-directory acm))))
  (let ((elc-root (file-name-as-directory (expand-file-name mcg-ext-elc-dir))))
    (setq load-path
          (seq-remove (lambda (dir)
                        (and (stringp dir)
                             (string-prefix-p
                              elc-root
                              (file-name-as-directory (expand-file-name dir)))))
                      load-path)))
  ;; emacs-jupyter calls (zmq-load) at compile time; letting that run
  ;; downloads a native module into the submodule directory during a build.
  (when (require 'zmq nil t)
    (advice-add 'zmq-load :override #'ignore))
  t)

(defun mcg-compile-ext--source-dirs ()
  "Return extension directories currently on the runtime `load-path'."
  (let* ((root (file-name-as-directory (expand-file-name mcg-extensions-dir)))
         (dirs (seq-filter
                (lambda (dir)
                  (and (stringp dir)
                       (file-directory-p dir)
                       (let ((full (file-name-as-directory (expand-file-name dir))))
                         (and (not (equal full root))
                              (string-prefix-p root full)))))
                load-path)))
    (sort (delete-dups
           (mapcar (lambda (dir)
                     (file-name-as-directory (expand-file-name dir)))
                   dirs))
          #'string<)))

(defun mcg-compile-ext--files ()
  "Return every loadable extension .el file, sorted."
  (let (files)
    (dolist (dir (mcg-compile-ext--source-dirs))
      (dolist (file (directory-files dir nil "^[^.].*\\.el\\'"))
        (push (expand-file-name file dir) files)))
    (sort (delete-dups files) #'string<)))

(defun mcg-compile-ext--no-byte-compile-p (file)
  "Return non-nil when FILE opts out of byte compilation."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((enable-local-variables :safe)
          (enable-local-eval nil))
      (hack-local-variables))
    (and (bound-and-true-p no-byte-compile) t)))

(defun mcg-compile-ext--elc-name (file)
  "Return the cache path where byte-compiling FILE writes its .elc."
  (let* ((root (file-name-as-directory (expand-file-name mcg-extensions-dir)))
         (relative (file-relative-name (expand-file-name file) root))
         (dest-root (file-name-as-directory (expand-file-name mcg-ext-elc-dir))))
    (expand-file-name (concat (file-name-sans-extension relative) ".elc")
                      dest-root)))

(defun mcg-compile-ext--count-warnings (from)
  "Count warnings logged after buffer position FROM in the compile log."
  (let ((log (get-buffer "*Compile-Log*")))
    (if (not (buffer-live-p log))
        0
      (with-current-buffer log
        (save-excursion
          (goto-char from)
          (how-many "Warning:" (point) (point-max)))))))

(defun mcg-compile-ext--outdated-p (file)
  "Return non-nil when FILE's cached .elc needs (re)compilation."
  (let ((elc (mcg-compile-ext--elc-name file)))
    (or (not (file-exists-p elc))
        (file-newer-than-file-p file elc)
        (file-newer-than-file-p mcg-compile-ext--stamp elc))))

(defun mcg-compile-ext--log-errors (from)
  "Return compiler error lines logged after buffer position FROM."
  (let ((log (get-buffer "*Compile-Log*")))
    (when (buffer-live-p log)
      (with-current-buffer log
        (save-excursion
          (goto-char from)
          (let (errors)
            (while (re-search-forward "^.*Error: .*$" nil t)
              (push (match-string-no-properties 0) errors))
            (nreverse errors)))))))

(defun mcg-compile-ext--compile-file (file)
  "Byte-compile FILE into its cache path.
Return `optional' when the only errors are missing optional
dependencies, non-nil on success, nil on a real failure."
  (let ((target (mcg-compile-ext--elc-name file))
        (log-before 0))
    (when (get-buffer "*Compile-Log*")
      (with-current-buffer "*Compile-Log*" (setq log-before (point-max))))
    (condition-case err
        (let* ((byte-compile-dest-file-function (lambda (_filename) target))
               (ok (progn
                     (make-directory (file-name-directory target) t)
                     (byte-compile-file file))))
          (setq mcg-compile-ext--warnings
                (+ mcg-compile-ext--warnings
                   (mcg-compile-ext--count-warnings log-before)))
          (when (and ok (not (file-exists-p target)))
            (setq ok nil))
          (if ok
              t
            ;; Drop any older .elc so runtime falls back to the source.
            (when (file-exists-p target)
              (delete-file target))
            (let* ((errors (mcg-compile-ext--log-errors log-before))
                   (optional-only
                    (and errors
                         (cl-every #'mcg-compile-ext--optional-failure-p
                                   errors))))
              (if optional-only
                  (progn
                    (princ (format "  SKIP %s (optional dependency unavailable)\n"
                                   (file-relative-name file mcg-compile-ext--root)))
                    'optional)
                (princ (format "  FAILED %s%s\n"
                               (file-relative-name file mcg-compile-ext--root)
                               (if errors
                                   (format ": %s" (car errors))
                                 "")))
                nil))))
      (error
       (when (file-exists-p target)
         (delete-file target))
       (let ((message (error-message-string err)))
         (if (mcg-compile-ext--optional-failure-p message)
             (progn
               (princ (format "  SKIP %s (optional dependency unavailable)\n"
                              (file-relative-name file mcg-compile-ext--root)))
               'optional)
           (princ (format "  FAILED %s: %s\n"
                          (file-relative-name file mcg-compile-ext--root)
                          message))
           nil))))))

(defun mcg-compile-extensions (&rest args)
  "Compile extensions into `.cache/ext-elc'.
ARGS is a plist: `:force' recompiles even when cached outputs are
current; `:strict' exits non-zero when any file failed to compile."
  (let* ((force (plist-get args :force))
         (strict (plist-get args :strict))
         (verbose (getenv "MCG_COMPILE_EXT_VERBOSE"))
         (compiled 0)
         (skipped 0)
         (ignored 0)
         (optional 0)
         (failed 0)
         (all-files (progn (mcg-compile-ext--setup)
                           (mcg-compile-ext--files)))
         (files nil))
    (dolist (file all-files)
      (if (mcg-compile-ext--no-byte-compile-p file)
          (setq ignored (1+ ignored))
        (push file files)))
    (setq files (nreverse files))
    (princ (format "Compiling %d extension files -> %s (%d no-byte-compile)\n"
                   (length files) mcg-ext-elc-dir ignored))
    (let ((inhibit-message (not verbose)))
      (dolist (file files)
        (if (and (not force) (not (mcg-compile-ext--outdated-p file)))
            (setq skipped (1+ skipped))
          (let ((result (mcg-compile-ext--compile-file file)))
            (cond ((eq result 'optional) (setq optional (1+ optional)))
                  (result (setq compiled (1+ compiled)))
                  (t (setq failed (1+ failed))))))))
    (princ (format "extension byte-compile: %d compiled, %d up to date, %d skipped (optional), %d failed, %d warnings\n"
                   compiled skipped optional failed mcg-compile-ext--warnings))
    (kill-emacs (if (and strict (> failed 0)) 1 0))))

(provide 'compile-ext)
;;; compile-ext.el ends here
