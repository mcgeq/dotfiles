;;; early-init.el --- Early Init for MCG Emacs -*- lexical-binding: t; -*-

;; Filename: early-init.el
;; Description: Early initialization before GUI
;; Author: mcge <mcgeq@outlook.com>
;; Copyright (C) 2024-2026, mcge, all rights reserved.
;; Create   Date: 2026-01-08
;; Version: 3.0
;; Keywords: early-init, frame, startup, performance
;; Compatibility: GNU Emacs 29.0+

;;; Commentary:
;;
;; This file is loaded before the GUI is initialized.
;; Settings here take effect before the first frame is created.
;;
;; Includes:
;; - Package initialization control
;; - GC and performance optimization
;; - Frame size and UI elements
;; - Native compilation settings
;;
;; Copy generated early-init.el to ~/.emacs.d/early-init.el
;;

;;; Executable Path

(defun mcg--early-init-git-usr-bin ()
  "Return Git's usr/bin directory, or nil when unavailable."
  (let* ((git (executable-find "git"))
         (cmd-dir (and git (file-name-directory git)))
         (git-root (and cmd-dir
                        (file-name-directory (directory-file-name cmd-dir)))))
    (when git-root
      (let ((dir (expand-file-name "usr/bin" git-root)))
        (and (file-directory-p dir) dir)))))

(defun mcg--early-init-use-gnu-ls ()
  "Prefer Git's GNU ls for Dired when the system has no usable ls.
Git on GNU/Linux and macOS lives outside a Git install tree, so the lookup
simply finds nothing there and the platform default stays untouched."
  (let* ((usr-bin (mcg--early-init-git-usr-bin))
         (name (if (eq system-type 'windows-nt) "ls.exe" "ls"))
         (ls (and usr-bin (expand-file-name name usr-bin))))
    (when (and ls (file-executable-p ls))
      (setq insert-directory-program ls
            ls-lisp-use-insert-directory-program t))))

(mcg--early-init-use-gnu-ls)

;;; Shell

(defun mcg--early-init-shell-program ()
  "Return the preferred shell executable on Windows, or nil to keep default."
  (when (eq system-type 'windows-nt)
    (or (executable-find "pwsh")
        (executable-find "powershell"))))

;; `shell.el' is not loaded yet during early-init; declare the variable to
;; avoid a byte-compiler warning about assigning a free variable.
(defvar explicit-shell-file-name)

(let ((shell (mcg--early-init-shell-program)))
  (when shell
    (setq shell-file-name shell
          explicit-shell-file-name shell
          ;; pwsh 不接受 cmd 的 /c，-Command 同时适用于 shell-command 与 compile。
          shell-command-switch "-Command")))

;;; Performance Optimization

;; Save original values for restoration after startup
(defvar mcg--file-name-handler-alist-original file-name-handler-alist
  "Original file-name-handler-alist.")

;; Disable GC and file-name-handler during startup for faster loading
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6
      file-name-handler-alist nil)

;; Keep redisplay enabled so Windows can paint the configured dark initial
;; frame immediately instead of showing an unpainted white window.

(defvar mcg--startup-redisplay-released nil
  "Non-nil once startup redisplay inhibition has been released.")

(defun mcg-release-startup-redisplay ()
  "Release startup redisplay inhibition once."
  (unless mcg--startup-redisplay-released
    (setq inhibit-redisplay nil
          inhibit-message nil
          mcg--startup-redisplay-released t)
    (redisplay)))

(add-hook 'window-setup-hook #'mcg-release-startup-redisplay)

;;; Native Compilation

(defvar mcg-early-init-eln-cache-dir nil
  "Native-comp ELN cache directory selected during early-init.")

(defun mcg--early-init-emacs-dir ()
  "Return the MCG Emacs root directory available during early-init."
  (let* ((init-file (or user-init-file
                        (expand-file-name "init.el" user-emacs-directory)))
         (init-dir (and init-file (file-name-directory init-file)))
         (init-dir-name (and init-dir
                             (file-name-nondirectory
                              (directory-file-name init-dir))))
         (parent-dir (and init-dir
                          (file-name-directory
                           (directory-file-name init-dir))))
         (parent-dir-name (and parent-dir
                               (file-name-nondirectory
                                (directory-file-name parent-dir)))))
    (file-name-as-directory
     (expand-file-name
      (cond
       ((and init-dir
             (file-exists-p (expand-file-name "site-lisp/config/init.el"
                                              init-dir)))
        init-dir)
       ((and (string= init-dir-name "config")
             (string= parent-dir-name "site-lisp"))
        (file-name-directory (directory-file-name parent-dir)))
       ((and user-emacs-directory
             (file-exists-p (expand-file-name "site-lisp/config/init.el"
                                              user-emacs-directory)))
        user-emacs-directory)
       (t user-emacs-directory))))))

(when (boundp 'native-comp-eln-load-path)
  (setq mcg-early-init-eln-cache-dir
        (expand-file-name ".cache/eln-cache/" (mcg--early-init-emacs-dir)))
  (unless (file-directory-p mcg-early-init-eln-cache-dir)
    (make-directory mcg-early-init-eln-cache-dir t))
  (if (fboundp 'startup-redirect-eln-cache)
      (startup-redirect-eln-cache mcg-early-init-eln-cache-dir)
    (setq native-comp-eln-load-path
          (cons mcg-early-init-eln-cache-dir
                (remove mcg-early-init-eln-cache-dir
                        native-comp-eln-load-path)))))

(when (featurep 'native-compile)
  ;; Silence compiler warnings
  (setq native-comp-async-report-warnings-errors nil)
  ;; Set compilation speed (2 = maximum optimization)
  (setq native-comp-speed 2))

;; The extension cache only holds byte-compiled .elc files without their
;; .el sources, so Emacs 31 warns when it cannot look up native .eln files
;; for them.  Suppress that warning category (async compiler warnings are
;; already disabled above).  Do not set
;; `native-comp-warning-on-missing-source' to nil: Emacs 31.1 then still
;; hashes the missing .el.gz source and fails to load the cached .elc.
(require 'warnings)
(add-to-list 'warning-suppress-log-types '(native-compiler))

;; Prefer loading newer files
(setq load-prefer-newer t)

;;; Frame Configuration

(defvar mcg-frame-width 0.58
  "Default frame width.

A float in (0.0, 1.0) is a fraction of the screen width.  Floats are used
for both dimensions because a column/line count silently overflows once
the font grows, and Windows then shrinks the frame to whatever fits.

On a 1920x1080 display 0.58 opens about 1114 pixels wide, leaving room for
other windows instead of nearly covering the desktop.")

(defvar mcg-frame-height 0.78
  "Default frame height, as a fraction of the screen height.

0.78 on a 1080p screen is about 842 pixels, comfortably above the
dashboard content while keeping clear of the taskbar.")

(defvar mcg-initial-frame-background "#232025"
  "Initial frame background color used before the theme is loaded.")

(defvar mcg-initial-frame-foreground "#efd5c5"
  "Initial frame foreground color used before the theme is loaded.")

(defvar mcg-frame-internal-border-width 8
  "Internal border width in pixels around every frame.

Text flush against the window edge is the main reason a default Emacs
frame looks cramped; a same-color border reads as padding.")

;; Set frame size and disable UI elements for initial and default frames
(setq default-frame-alist
      `((width . ,mcg-frame-width)
        (height . ,mcg-frame-height)
        (background-color . ,mcg-initial-frame-background)
        (foreground-color . ,mcg-initial-frame-foreground)
        (internal-border-width . ,mcg-frame-internal-border-width)
        (internal-border-color . ,mcg-initial-frame-background)
        (vertical-scroll-bars . nil)
        (horizontal-scroll-bars . nil)
        (tool-bar-lines . 0)
        (menu-bar-lines . 0)))

(setq initial-frame-alist default-frame-alist)

;; Disable UI elements (must set variables before modes are loaded)
(setq tool-bar-mode nil
      menu-bar-mode nil
      scroll-bar-mode nil)

;; Window dividers: a 1px line between windows instead of the default wide
;; gap.  Bottom edges matter as much as right ones here: the inactive mode
;; line is tinted to the frame colour, so stacked windows would otherwise fuse.
(setq window-divider-default-places 'right-and-bottom
      window-divider-default-right-width 1
      window-divider-default-bottom-width 1)

(defun mcg--enable-window-dividers ()
  "Enable `window-divider-mode' once startup has settled."
  (when (fboundp 'window-divider-mode)
    (window-divider-mode 1)))

;; `after-init-hook', not `window-setup-hook': touching window parameters
;; while the initial frame is still being laid out invites resize churn.
(add-hook 'after-init-hook #'mcg--enable-window-dividers)

;; Frame resize behavior
(setq frame-resize-pixelwise t)
(setq frame-inhibit-implied-resize t)

;;; Terminal Capabilities (TTY)

;; `term/tmux.el' / `term/screen.el' are not loaded yet during early-init.
(defvar xterm-tmux-extra-capabilities)
(defvar xterm-screen-extra-capabilities)
(defvar xterm-set-window-title)
(defvar xterm-update-cursor)
(defvar xterm-max-cut-length)

(setq xterm-tmux-extra-capabilities '(modifyOtherKeys setSelection)
      xterm-screen-extra-capabilities '(modifyOtherKeys setSelection))

;; Emacs 31.1+：把 cursor-type（如 bar）映射为终端光标形状（DECSCUSR）。
(setq xterm-update-cursor 'type)

;; 让 Emacs 把 frame title 写给终端，tmux 的 pane title / set-titles 可读取。
(setq xterm-set-window-title t)

;; OSC 52 单次上限（默认 100000 字节 base64，约 75KB）。
(setq xterm-max-cut-length 1000000)

;;; Startup Screen

;; Disable startup screen and messages
(setq inhibit-startup-screen t)
(setq inhibit-startup-message t)
(setq inhibit-startup-echo-area-message user-login-name)

;;; Windows Encoding

(when (eq system-type 'windows-nt)
  (setq locale-coding-system 'utf-8)
  (set-default-coding-systems 'utf-8)
  (prefer-coding-system 'utf-8)
  (setq process-coding-system-alist
        (append '(("grep" . (utf-8 . utf-8))
                  ("rg" . (utf-8 . utf-8)))
                process-coding-system-alist)))

;;; early-init.el ends here
