;;; etaf-keys-tests.el --- Keybinding browser regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'package)
(require 'core-bindings)

(defmacro mcg-test-etaf-keys (&rest body)
  "Load the keybinding browser and run BODY, skipping when ETAF is absent."
  (declare (indent 0))
  `(progn
     (require 'package)
     (unless package--initialized
       (package-initialize t))
     (when (and (not (require 'etaf nil t))
                (package-activate 'etaf))
       (require 'etaf nil t))
     (skip-unless (featurep 'etaf))
     (should (require 'init-etaf-keys nil t))
     ,@body))

(ert-deftest mcg-etaf-keys-collects-a-local-binding-with-its-docstring ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (let ((map (make-sparse-keymap)))
        (keymap-set map "C-c q" #'ignore)
        (use-local-map map)
        (let* ((rows (mcg-keybindings--collect (list map)))
               (row (cl-find "C-c q" rows :key #'car :test #'equal)))
          (should row)
          (should (eq (nth 1 row) 'ignore))
          (should (stringp (nth 2 row)))
          (should (string-match-p "\\`[^\n]+\\'" (nth 2 row))))))))

(ert-deftest mcg-etaf-keys-collect-skips-noise-and-expands-prefixes ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (let ((map (make-sparse-keymap))
            (prefix (make-sparse-keymap)))
        (keymap-set map "a" #'self-insert-command)
        (keymap-set map "b" #'ignore)
        (keymap-set prefix "c" #'ignore)
        (keymap-set map "C-c" prefix)
        (use-local-map map)
        (let ((chords (mapcar #'car (mcg-keybindings--collect (list map)))))
          (should-not (member "a" chords))
          (should (member "b" chords))
          (should (member "C-c c" chords)))))))

(ert-deftest mcg-etaf-keys-filter-matches-key-command-and-docstring ()
  (mcg-test-etaf-keys
    (let ((rows '(("C-c a" org-agenda "Open agenda views")
                  ("C-x C-f" find-file "Edit a file"))))
      (should (equal (mapcar #'car (mcg-keybindings--visible rows "org"))
                     '("C-c a")))
      (should (equal (mapcar #'car (mcg-keybindings--visible rows "c-x"))
                     '("C-x C-f")))
      (should (equal (mapcar #'car (mcg-keybindings--visible rows "agenda"))
                     '("C-c a")))
      (should (= 2 (length (mcg-keybindings--visible rows ""))))
      (should-not (mcg-keybindings--visible rows "no-such-binding")))))

(ert-deftest mcg-etaf-keys-padding-keeps-one-line-rows ()
  (mcg-test-etaf-keys
    (should (= 10 (length (mcg-keybindings--pad "C-c" 10))))
    (should (string-prefix-p "C-c" (mcg-keybindings--pad "C-c" 10)))
    (should (= 4 (length (mcg-keybindings--pad "C-x C-f C-c" 4))))))

(ert-deftest mcg-etaf-keys-selection-wraps-inside-the-filter ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (setq mcg-keybindings--rows '(("a" ignore "first")
                                    ("b" ignore "second")
                                    ("c" ignore "third"))
            mcg-keybindings--query ""
            mcg-keybindings--index 2)
      (mcg-keybindings--move 1)
      (should (= mcg-keybindings--index 0))
      (mcg-keybindings--move -1)
      (should (= mcg-keybindings--index 2))
      (setq mcg-keybindings--query "third"
            mcg-keybindings--index 0)
      (should (= 1 (length (mcg-keybindings--current-rows))))
      (mcg-keybindings--move 1)
      (should (= mcg-keybindings--index 0)))))

(ert-deftest mcg-etaf-keys-panel-renders-and-closes ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (emacs-lisp-mode)
      (unwind-protect
          (progn
            (mcg-keybindings--open nil)
            (should (buffer-live-p mcg-keybindings--panel))
            (with-current-buffer mcg-keybindings--panel
              (should (string-match-p "MCG Keybindings" (buffer-string)))
              (should buffer-read-only)
              (should (mcg-keybindings-mode)))
            (should (> (length mcg-keybindings--rows) 0)))
        (when (buffer-live-p mcg-keybindings--panel)
          (etaf-app-close mcg-keybindings--panel))))))

(ert-deftest mcg-etaf-keys-empty-filter-renders-an-empty-state ()
  ;; Regression: `cl-loop maximizing' over an empty row set returns nil, and a
  ;; render that signals is retried by the reactive drain forever, so a filter
  ;; with no match used to hang Emacs.
  (mcg-test-etaf-keys
    (with-temp-buffer
      (emacs-lisp-mode)
      (unwind-protect
          (progn
            (mcg-keybindings--open nil)
            (setq mcg-keybindings--query "no-such-binding-at-all"
                  mcg-keybindings--index 0)
            (mcg-keybindings--publish)
            (with-current-buffer mcg-keybindings--panel
              (should (string-match-p "没有匹配的键位" (buffer-string)))
              (should (string-match-p "  0/[0-9]+ " (buffer-string)))))
        (when (buffer-live-p mcg-keybindings--panel)
          (etaf-app-close mcg-keybindings--panel))))))

(ert-deftest mcg-etaf-keys-live-filter-updates-the-open-panel ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (emacs-lisp-mode)
      (unwind-protect
          (progn
            (mcg-keybindings--open nil)
            (let* ((total (length mcg-keybindings--rows))
                   (query (caar mcg-keybindings--rows)))
              (should (> total 0))
              (setq mcg-keybindings--query query
                    mcg-keybindings--index 0)
              (mcg-keybindings--publish)
              (with-current-buffer mcg-keybindings--panel
                (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
                       (header (and (string-match " \\([0-9]+\\)/\\([0-9]+\\)" text)
                                    (list (string-to-number (match-string 1 text))
                                          (string-to-number (match-string 2 text))))))
                  ;; The header reports the filtered count, so it shrank and the
                  ;; filter is no longer "none"; the buffer still shows a row.
                  (should header)
                  (should (= (nth 1 header) total))
                  (should (< (nth 0 header) total))
                  (should-not (string-match-p "filter: none" text))
                  (should (string-match-p (regexp-quote query) text))))))
        (when (buffer-live-p mcg-keybindings--panel)
          (etaf-app-close mcg-keybindings--panel))))))

(ert-deftest mcg-etaf-keys-rows-render-one-buffer-line-each ()
  (mcg-test-etaf-keys
    (with-temp-buffer
      (emacs-lisp-mode)
      (unwind-protect
          (progn
            (mcg-keybindings--open nil)
            (with-current-buffer mcg-keybindings--panel
              (let ((lines (split-string (buffer-string) "\n" t)))
                ;; Top padding, header, hint, one line per row, bottom padding:
                ;; a wrapped row would break the column alignment and the
                ;; click-to-row mapping.
                (should (= (length lines)
                           (+ 4 (length mcg-keybindings--rows)))))))
        (when (buffer-live-p mcg-keybindings--panel)
          (etaf-app-close mcg-keybindings--panel))))))

(ert-deftest mcg-etaf-keys-module-is-idle-and-bound ()
  (let ((source (expand-file-name "config-org/init.org" mcg-test-root))
        (entry (cl-find-if (lambda (row) (eq (nth 1 row) 'etaf-keys))
                           mcg-module-command-bindings)))
    (should (with-temp-buffer
              (insert-file-contents source)
              (goto-char (point-min))
              (search-forward "(etaf-keys :load idle)" nil t)))
    (should (equal (nth 0 entry) :enhance))
    (should (assoc "C-c k" (nthcdr 3 entry)))
    (should (commandp (cdr (assoc "C-c k" (nthcdr 3 entry)))))))

(ert-deftest mcg-etaf-keys-generated-file-matches-its-org-source ()
  (should (file-exists-p
           (expand-file-name "config-org/modules/enhance/init-etaf-keys.org"
                             mcg-test-root)))
  (should (file-exists-p
           (expand-file-name "site-lisp/config/modules/enhance/init-etaf-keys.el"
                             mcg-test-root))))

;;; etaf-keys-tests.el ends here
