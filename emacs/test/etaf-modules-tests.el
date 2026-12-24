;;; etaf-modules-tests.el --- Module browser regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'package)
(require 'core-modules)

(defvar mcg-org-submodules)

(defmacro mcg-test-etaf-modules (&rest body)
  "Load the module browser with a small fixture and run BODY."
  (declare (indent 0))
  `(progn
     (mcg-test-package-initialize)
     (when (and (not (require 'etaf nil t))
                (package-activate 'etaf))
       (require 'etaf nil t))
     (skip-unless (featurep 'etaf))
     (should (require 'init-etaf-modules nil t))
     (let ((mcg-modules-alist '((:ui . (font ef-themes org))
                                (:editor . (dirvish))
                                (:completion . (consult))))
           (mcg-disabled-modules '((:tools . (magit))))
           (mcg-loaded-modules '((:ui . font)
                                 (:ui . ef-themes)
                                 (:ui . org)
                                 (:editor . dirvish)))
           (mcg-deferred-modules nil)
           (mcg-module-load-errors nil)
           (mcg-idle-load-modules nil)
           (mcg-module-metadata-alist '(((:ui . font) :load immediate)
                                        ((:ui . ef-themes) :load immediate)
                                        ((:ui . org) :load idle)
                                        ((:editor . dirvish) :load idle)
                                        ((:completion . consult) :load immediate)
                                        ((:tools . magit) :load idle)))
           (mcg-org-submodules '(org-modern org-appear org-download)))
       ,@body)))

(defun mcg-test-etaf-modules--open ()
  "Open the browser on the fixture and return its buffer name."
  (mcg-etaf-modules--open nil)
  mcg-etaf-modules--panel)

(defun mcg-test-etaf-modules--panel-text ()
  "Return the current panel contents as one plain string."
  (with-current-buffer mcg-etaf-modules--panel
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest mcg-module-snapshot-classifies-statuses-and-order ()
  (mcg-test-etaf-modules
    (let* ((mcg-loaded-modules '((:ui . font)
                                 (:ui . org)
                                 (:editor . dirvish)))
           (mcg-deferred-modules
            '(((:ui . ef-themes) "\\.ya?ml\\'" . yaml-mode)))
           (mcg-module-load-errors
            '(((:ui . org) :error "boom")))
           (rows (mcg--module-snapshot)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :module))
                             rows)
                     '(font ef-themes org dirvish consult magit)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :status))
                             rows)
                     '(loaded deferred error loaded pending disabled)))
      (should (equal (plist-get (nth 1 rows) :trigger)
                     '("\\.ya?ml\\'" . yaml-mode)))
      (should (equal (plist-get (nth 2 rows) :error) "boom"))
      (should-not (plist-get (nth 5 rows) :enabled))
      (let ((summary (mcg--module-summary)))
        (should (= (plist-get summary :enabled) 5))
        (should (= (plist-get summary :loaded) 3))
        (should (= (plist-get summary :deferred) 1))
        (should (= (plist-get summary :errors) 1))))))

(ert-deftest mcg-module-snapshot-text-fallback-still-lists-modules ()
  (mcg-test-etaf-modules
    (let ((content (mcg--list-modules-content)))
      (should (stringp content))
      (should (string-match-p "MCG 模块列表" content))
      (should (string-match-p "font" content))
      (should (string-match-p "magit" content)))))

(ert-deftest mcg-etaf-modules-filter-matches-category-query-and-status ()
  (mcg-test-etaf-modules
    (let ((rows (mcg--module-snapshot)))
      (should (= 6 (length (mcg-etaf-modules--filtered rows 'all "" 'all))))
      (should (equal (mapcar (lambda (entry) (plist-get entry :module))
                             (mcg-etaf-modules--filtered rows :ui "" 'all))
                     '(font ef-themes org)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :module))
                             (mcg-etaf-modules--filtered rows :ui "org-modern" 'all))
                     '(org)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :module))
                             (mcg-etaf-modules--filtered rows 'all "" 'unloaded))
                     '(consult)))
      (should-not (mcg-etaf-modules--filtered rows 'all "no-such-module" 'all))
      (should (equal (mcg-etaf-modules--categories rows)
                     '((all . 6) (:ui . 3) (:editor . 1)
                       (:completion . 1) (:tools . 1)))))))

(ert-deftest mcg-etaf-modules-panel-renders-and-closes ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (should (buffer-live-p mcg-etaf-modules--panel))
          (with-current-buffer mcg-etaf-modules--panel
            (should buffer-read-only)
            (should (mcg-etaf-modules-mode)))
          (let ((text (mcg-test-etaf-modules--panel-text)))
            (should (string-match-p "MCG Modules" text))
            (should (string-match-p "已启用 5" text))
            (should (string-match-p "全部 (6)" text))
            (should (string-match-p "ui (3)" text))
            (should (string-match-p "选中: ui/font" text))
            (should (string-match-p "q 关闭" text))))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-rows-stay-aligned-in-one-line-each ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (with-current-buffer mcg-etaf-modules--panel
            (let* ((lines (split-string (buffer-string) "\n"))
                   (rows (seq-take (seq-drop lines 5) 6))
                   (names '("font" "ef-themes" "org" "dirvish" "consult" "magit"))
                   (columns (cl-loop for line in rows
                                     for name in names
                                     for pos = (string-match (regexp-quote name)
                                                             line)
                                     collect (and pos
                                                  (string-width
                                                   (substring line 0 pos))))))
              (should (= (length rows) 6))
              (should (seq-every-p #'numberp columns))
              (should (= 1 (length (delete-dups (copy-sequence columns)))))
              ;; One line per module row: no wrapped continuation lines.
              (should (<= (length lines) 16)))))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-empty-filter-renders-an-empty-state ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (setq mcg-etaf-modules--query "no-such-module-at-all"
                mcg-etaf-modules--index 0)
          (mcg-etaf-modules--publish)
          (let ((text (mcg-test-etaf-modules--panel-text)))
            (should (string-match-p "没有匹配的模块" text))
            (should (string-match-p "选中: —" text))
            (should-not (string-match-p "● font" text))))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-live-filter-and-status-cycle-update-panel ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (setq mcg-etaf-modules--query "magit"
                mcg-etaf-modules--index 0)
          (mcg-etaf-modules--publish)
          (let ((text (mcg-test-etaf-modules--panel-text)))
            (should (string-match-p "magit" text))
            (should-not (string-match-p "ef-themes" text)))
          (mcg-etaf-modules-clear-filters)
          (mcg-etaf-modules-cycle-status)
          (should (eq mcg-etaf-modules--status-filter 'unloaded))
          (let ((text (mcg-test-etaf-modules--panel-text)))
            (should (string-match-p "consult" text))
            (should-not (string-match-p "ef-themes" text))
            (should (string-match-p "状态: 未加载" text))))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-selection-and-category-wrap ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (mcg-etaf-modules-next)
          (should (= mcg-etaf-modules--index 1))
          (should (string-match-p "选中: ui/ef-themes"
                                  (mcg-test-etaf-modules--panel-text)))
          (mcg-etaf-modules-previous)
          (mcg-etaf-modules-previous)
          (should (= mcg-etaf-modules--index 5))
          (should (string-match-p "选中: tools/magit"
                                  (mcg-test-etaf-modules--panel-text)))
          (mcg-etaf-modules-next-category)
          (should (eq mcg-etaf-modules--category :ui))
          (should (= mcg-etaf-modules--index 0))
          (let ((text (mcg-test-etaf-modules--panel-text)))
            (should (string-match-p "ui (3)" text))
            (should-not (string-match-p "dirvish" text)))
          (mcg-etaf-modules-previous-category)
          (should (eq mcg-etaf-modules--category 'all)))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-reload-calls-reload-and-refreshes ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (let (calls)
            (cl-letf (((symbol-function 'mcg/reload-module)
                       (lambda (category module)
                         (push (cons category module) calls)
                         t)))
              (mcg-etaf-modules-reload)
              (should (equal calls '((:ui . font))))))
          (should (buffer-live-p mcg-etaf-modules--panel)))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-scroll-window-keeps-selection-visible ()
  (should (equal (mcg-etaf-modules--scroll-window 0 0 4) '(0 . 0)))
  (should (equal (mcg-etaf-modules--scroll-window 3 2 4) '(0 . 3)))
  (should (equal (mcg-etaf-modules--scroll-window 6 0 4) '(0 . 4)))
  (should (equal (mcg-etaf-modules--scroll-window 6 7 4) '(2 . 4))))

(ert-deftest mcg-etaf-modules-pinned-header-scrolls-rows-inside-buffer ()
  (mcg-test-etaf-modules
    (let ((mcg-etaf-modules--height 12)
          (recentered nil))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'recenter)
                       (lambda (&rest _) (setq recentered t))))
              (mcg-test-etaf-modules--open)
              ;; Only four module rows fit below the pinned header.
              (let ((text (mcg-test-etaf-modules--panel-text)))
                (should (string-match-p "MCG Modules" text))
                (should (string-match-p "font" text))
                (should-not (string-match-p "magit" text)))
              (dotimes (_ 5)
                (mcg-etaf-modules-next))
              (let* ((text (mcg-test-etaf-modules--panel-text))
                     (lines (split-string text "\n")))
                (should (= mcg-etaf-modules--index 5))
                ;; Header and key hints stay at the top; later rows replace earlier rows.
                (should (string-match-p "MCG Modules" (nth 1 lines)))
                (should (string-match-p "q 关闭" (nth 3 lines)))
                (should (string-match-p "分类" (nth 4 lines)))
                (should (string-match-p "magit" text))
                (should (string-match-p "选中: tools/magit" text))
                (should-not (string-match-p "font" text))
                (should (<= (length lines) 12)))
              (should-not recentered)))
        (when (buffer-live-p mcg-etaf-modules--panel)
          (etaf-app-close mcg-etaf-modules--panel))))))

(ert-deftest mcg-etaf-modules-tab-cycles-categories-not-ebox-focus ()
  (mcg-test-etaf-modules
    (unwind-protect
        (progn
          (mcg-test-etaf-modules--open)
          (with-current-buffer mcg-etaf-modules--panel
            (let* ((runtime (etaf-runtime-for-buffer (current-buffer)))
                   (map (and runtime (etaf-runtime-keymap runtime))))
              (should map)
              (should (eq (lookup-key map (vconcat (kbd "TAB")))
                          #'mcg-etaf-modules-next-category))
              (should (eq (lookup-key map (vconcat (kbd "<tab>")))
                          #'mcg-etaf-modules-next-category))
              (should (eq (lookup-key map (vconcat (kbd "S-TAB")))
                          #'mcg-etaf-modules-previous-category))
              (should (eq (lookup-key map (vconcat (kbd "<backtab>")))
                          #'mcg-etaf-modules-previous-category)))))
      (when (buffer-live-p mcg-etaf-modules--panel)
        (etaf-app-close mcg-etaf-modules--panel)))))

(ert-deftest mcg-etaf-modules-module-is-idle-and-generated ()
  (let ((source (expand-file-name "config-org/init.org" mcg-test-root)))
    (should (with-temp-buffer
              (insert-file-contents source)
              (goto-char (point-min))
              (search-forward "(etaf-modules :load idle)" nil t))))
  (should (file-exists-p
           (expand-file-name "config-org/modules/enhance/init-etaf-modules.org"
                             mcg-test-root)))
  (should (file-exists-p
           (expand-file-name "site-lisp/config/modules/enhance/init-etaf-modules.el"
                             mcg-test-root))))

;;; etaf-modules-tests.el ends here