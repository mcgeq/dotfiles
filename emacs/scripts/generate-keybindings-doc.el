;;; generate-keybindings-doc.el --- Generate KEYBINDINGS reference -*- lexical-binding: t; -*-
;;
;; Regenerate KEYBINDINGS.org and KEYBINDINGS.zh-CN.org from the runtime
;; keybinding registry.  Mode-local bindings are registered while modules
;; load (and, for lsp-bridge, from a mode hook), so this script boots the
;; full config and loads every enabled module before rendering.
;;
;; Usage:
;;   emacs -Q --batch -l scripts/generate-keybindings-doc.el \
;;     --eval "(mcg-generate-keybindings-doc-batch)"
;;
;; or simply:
;;   make keybindings

;;; Code:

(defconst mcg-keybindings-doc--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "Repository emacs/ directory this script lives under.")

(defun mcg-generate-keybindings-doc-batch ()
  "Load the full config and regenerate the keybindings reference."
  (let* ((root mcg-keybindings-doc--root)
         (config-dir (expand-file-name "site-lisp/config" root)))
    (setq user-emacs-directory root)
    (add-to-list 'load-path config-dir)
    (add-to-list 'load-path (expand-file-name "core" config-dir))
    (load (expand-file-name "init.el" config-dir) nil t)
    ;; Load every enabled module so mode-local maps are populated.  A module
    ;; whose external dependency is missing (e.g. an uninstalled submodule)
    ;; simply stays unloaded; the rest of the reference is still useful.
    (ignore-errors (mcg-load-all-modules))
    ;; LSP Bridge binds its map from `lsp-bridge-mode-hook'; trigger the setup
    ;; once so its keys enter the registry without opening an LSP buffer.
    (when (fboundp 'mcg-lsp-setup-keybindings)
      (ignore-errors (mcg-lsp-setup-keybindings)))
    (dolist (err mcg-module-load-errors)
      (princ (format "warning: module %S/%S did not load\n"
                     (plist-get (cdr err) :category)
                     (plist-get (cdr err) :module))))
    (mcg-generate-keybindings-docs root)
    (let ((local-maps 0))
      (dolist (entry (mcg--keybinding-map-labels))
        (unless (eq (car entry) global-map)
          (setq local-maps (1+ local-maps))))
      (princ (format "KEYBINDINGS: %d global bindings, %d mode-local maps, %d conflicts\n"
                     (length (mcg-list-keybindings global-map))
                     local-maps
                     (length mcg-keybinding-conflicts))))
    (kill-emacs (if mcg-keybinding-conflicts 1 0))))

(provide 'generate-keybindings-doc)
;;; generate-keybindings-doc.el ends here
